(ns clojure-lsp.element
  "A columnar store for analysis elements, and a map-shaped view onto it.

  WHY. Measured on clojure-lsp analysing itself and its full dependency
  classpath (123,415 elements): the analysis as a map of maps is 61.7 MiB
  against 27.1 MiB as columns, and 56% of the live heap was persistent-map
  spine rather than the data in it — 953,168 `Object[]` instances for 123k
  elements. Sharing equal values (see `kondo/canonicalize-element`) removes
  duplicate VALUES; only a column layout removes the per-element map.

  SHAPE. Every value, positions included, is interned to an int id; id 0
  means absent, so a column is an `int[]` and a missing key costs nothing.
  Keys carried by at least `density-threshold` of elements get a dense
  column; the rest get parallel `int[]` handles and `Object[]` values,
  binary-searched — measured 13.7 MiB as `HashMap<Integer,Object>` against
  6.2 MiB as parallel arrays holding values directly, and less again with the
  values interned like the dense ones.

  THE SEAM IS THE URI, NOT THE ELEMENT. clojure-lsp never edits an element;
  it replaces one uri's analysis wholesale, from six sites in
  `file_management`, on every debounced keystroke. So the columns are cut per
  uri — a `Block` of ~97 elements — over ONE process-wide `Interner`. Updating
  a uri builds a new block and assocs it in; ids stay comparable across blocks
  because the interner is shared, and nothing else in the db moves. A single
  global store would have to refreeze 124k elements (386 ms) to absorb one
  keystroke, which is why it is not one.

  THE EXIT. `Elem` reads single keys straight out of its block and materialises
  a plain map only for operations that genuinely need one — `seq`, `=`, `hash`,
  `assoc`, `dissoc`, `count`. That keeps `(:name e)` and `{:keys [name]}` free,
  keeps `:analysis` in its existing `{uri {bucket [...]}}` shape so no call site
  changes, and leaves the query-template sites in `queries.clj` — which `assoc`
  onto elements — falling out to a map exactly where they already did."
  (:require
   [clojure-lsp.intern :as si]
   [clojure-lsp.logger :as logger])
  (:import
   [clojure.lang Associative Counted IEditableCollection IFn IHashEq IMeta
    IObj Indexed IPersistentCollection IPersistentMap ILookup MapEntry
    MapEquivalence IReduceInit Seqable Sequential Util]
   [java.util ArrayList Arrays HashMap]))

(set! *warn-on-reflection* true)

(def density-threshold
  "Fraction of elements that must carry a key before it earns a dense column.
  0.16 splits the measured corpus 24 dense / 43 sparse; the 24 are exactly the
  keys the access-frequency count found hot in `lib/src`."
  ;; 0.5, not 0.16. A dense column costs 4 bytes per element unconditionally;
  ;; a sparse entry costs 8 bytes but only for elements that HAVE the key. The
  ;; break-even is therefore exactly half, and 0.16 put eleven keys on the wrong
  ;; side of it -- :meta at 16.9% presence was paying for 128,451 slots to hold
  ;; 21,708 values. Measured: those eleven occupy 5,651,844 bytes as columns
  ;; against 3,095,000 as sparse pairs.
  0.5)

(defprotocol ^:private IMaterialise
  (^:private -as-map [this]
    "The element as a plain map. Every whole-map operation goes through here
    and none of the single-key ones do, so it stays off the hot path."))

(def ^:private TAG-SHIFT
  "28, not 29. The id must stay a positive int: with a 29-bit shift the tag
  space runs out at 3, and T-OBJ = 5 shifted left by 29 is 2,684,354,560 --
  past Integer/MAX_VALUE, so every boxed value got a negative id and the column
  write threw. At 28 the seven tags top out at exactly MAX_VALUE."
  28)
(def ^:private ID-MASK (dec (bit-shift-left 1 TAG-SHIFT)))
(def ^:private T-SYM 1)
(def ^:private T-STR 2)
(def ^:private T-KW  3)
(def ^:private T-INT 4)   ; the value itself, inline — no object at all
(def ^:private T-OBJ 5)

(deftype Interner [^clojure_lsp.intern.StringTable text
                   ^ArrayList others
                   ^HashMap other-idx]
  Object
  (toString [_] (str "#Interner{:text " (si/size text) ", :other " (.size others) "}")))

(defn interner
  "A value pool where the index holds no values.

  Text — symbols, strings, keywords — goes into ONE packed table, and the id
  carries a 3-bit tag saying how to rebuild it. Sharing one table across the
  three types is deliberate: the symbol `foo`, the string \"foo\" and `:foo`
  are one run of bytes and three ids. Measured on the real corpus, 26,637
  string-like values are 23,741 distinct byte-runs.

  The tag is also what makes that safe. Stringifying all three into a single
  untagged table silently conflates them — which is why defnet keeps four
  separate tables, and why one table plus a tag gets the same correctness with
  the sharing kept.

  READS ALLOCATE. `(:name e)` reconstructs a symbol from bytes every time,
  where the old pool handed back one shared instance. That is the trade the
  packing makes, and it is why comparisons belong on ids: two elements with
  the same name have the same id, and `=` on the reconstructed symbols is the
  slow way to learn what an int comparison already knew.

  Small integers are encoded IN the id and never become objects. Everything
  else — maps, sets, vectors — falls back to a boxed pool, which is the layer
  still worth attacking: measured, 4,697 vectors cost 1.5 MiB, and they are
  vectors OF strings that belong in the text table as id arrays."
  []
  (->Interner (si/table) (ArrayList.) (HashMap.)))

(defn text-size
  "Distinct byte runs in the text table. Sharing is visible here, not as
  object identity."
  ^long [^Interner in]
  (si/size (.-text in)))

(defn ^:private intern! ^long [^Interner in v]
  (let [txt (fn ^long [^long tag ^String s]
              (bit-or (bit-shift-left tag TAG-SHIFT) (si/intern! (.-text in) s)))]
    (cond
      (symbol? v)  (txt T-SYM (str v))
      (string? v)  (txt T-STR v)
      (keyword? v) (txt T-KW (subs (str v) 1))
      (and (integer? v) (<= 0 (long v) ID-MASK))
      (bit-or (bit-shift-left T-INT TAG-SHIFT) (long v))
      :else
      ;; class-tagged key: a java.util.HashMap compares with .equals, and
      ;; APersistentVector.equals is true for ANY equal java.util.List, so a
      ;; vector and an equal list collapsed to one id and whichever arrived
      ;; first won -- turning (conj v x) into a prepend. Reinstated after the
      ;; rewrite above dropped it and a test caught the prepend.
      (let [^HashMap idx (.-other-idx in)
            v (if (coll? v) [(class v) v] v)]
        (or (.get idx v)
            (let [^ArrayList os (.-others in)
                  i (.size os)]
              (.add os (if (vector? v) (second v) v))
              (.put idx v (bit-or (bit-shift-left T-OBJ TAG-SHIFT) i))
              (.get idx v)))))))

(defn ^:private ivalue [^Interner in ^long id]
  (let [tag (bit-shift-right id TAG-SHIFT)
        i   (bit-and id ID-MASK)]
    (condp == tag
      T-SYM (symbol (si/str-of (.-text in) i))
      T-STR (si/str-of (.-text in) i)
      T-KW  (keyword (si/str-of (.-text in) i))
      T-INT i
      (.get ^ArrayList (.-others in) (int i)))))

(deftype Block [^int n dense cols side ^Interner in]
  Object
  (toString [_] (str "#Block{:n " n ", :dense " (count dense) ", :sparse " (count side) "}")))

(def ^:private none ::none)

(def raw-int-keys
  "Dense keys whose values are stored RAW in their column, not as interned ids.

  Interning is wrong for these twice over. An id is not order-preserving, so
  `(<= name-row row name-end-row)` — the predicate under every cursor query —
  cannot run on a column without dereferencing every entry, which defeats the
  point of having columns. And interning a position saves nothing: the column
  holds four bytes either way, while the pool additionally retains a boxed
  Integer per distinct value.

  Rehydrated as `long`. Clojure `=` and `hash` agree across Integer and Long
  for integral values, so an element round-trips equal either way.
  Only the ones that are ALSO dense get a raw column; the rest
  (:scope-end-*, :alias-*, :varargs-min-arity) are sparse, and sparse values
  are interned like any other, so this set only bites where the two overlap."
  #{:row :col :end-row :end-col :name-row :name-col :name-end-row :name-end-col
    :arity :id :varargs-min-arity :scope-end-row :scope-end-col
    :alias-row :alias-col :alias-end-row :alias-end-col})

(def ^:private absent-int Integer/MIN_VALUE)


(defn ^:private col-get [^Block s k ^long i]
  (if-let [^ints c (get (.cols s) k)]
    (if (raw-int-keys k)
      (let [v (aget c i)] (if (== v absent-int) none (long v)))
      (let [id (aget c i)] (if (zero? id) none (ivalue (.in s) id))))
    none))

(defn ^:private side-get [^Block s k ^long i]
  (if-let [[^ints ha ^ints va] (get (.side s) k)]
    (let [j (Arrays/binarySearch ha (int i))]
      (if (neg? j) none (ivalue (.in s) (aget va j))))
    none))

(defn ^:private elem-get [^Block s k ^long i]
  (let [v (col-get s k i)]
    (if (identical? none v) (side-get s k i) v)))

(defn ^:private materialise [^Block s ^long i]
  (persistent!
    (reduce (fn [m k]
              (let [v (side-get s k i)]
                (if (identical? none v) m (assoc! m k v))))
            (reduce (fn [m k]
                      (let [v (col-get s k i)]
                        (if (identical? none v) m (assoc! m k v))))
                    (transient {}) (.dense s))
            (keys (.side s)))))

(deftype Elem [^Block store ^int handle]
  IMaterialise
  ;; NOT memoized, deliberately. Caching the materialised map turns the
  ;; flyweight back into the thing it replaces, and it does so through
  ;; operations nobody thinks of as expensive: one `(= orig e)` sweep over the
  ;; corpus populated 124,587 caches and took the store from 17.8 MiB to
  ;; 77.3 MiB — measured, by a test harness doing exactly that. A rare cost
  ;; paid twice beats a rare cost retained forever.
  (-as-map [_] (materialise store handle))

  ILookup
  (valAt [_ k] (let [v (elem-get store k handle)] (when-not (identical? none v) v)))
  (valAt [_ k nf] (let [v (elem-get store k handle)] (if (identical? none v) nf v)))

  ;; A map is callable. clojure-lsp hands elements to third-party linters
  ;; (custom_linters_api), which have every right to call one.
  IFn
  (invoke [this k] (.valAt this k))
  (invoke [this k nf] (.valAt this k nf))

  Associative
  (containsKey [_ k] (not (identical? none (elem-get store k handle))))
  (entryAt [_ k] (let [v (elem-get store k handle)]
                   (when-not (identical? none v) (MapEntry/create k v))))
  (assoc [this k v] (assoc ^IPersistentMap (-as-map this) k v))

  ;; IPersistentMap and java.util.Map are BOTH load-bearing for equality, not
  ;; ceremony: APersistentMap.equiv opens with `instanceof Map`, so without
  ;; java.util.Map every `(= some-map elem)` in the codebase silently returns
  ;; false while `(= elem some-map)` returns true. A test caught exactly that.
  ;; MapEquivalence is a marker with no methods, and without it
  ;; APersistentMap.equiv rejects any IPersistentMap outright — the second
  ;; guard after the `instanceof Map` one. Both are needed; neither is enough.
  MapEquivalence

  IPersistentMap
  (assocEx [this k v] (.assocEx ^IPersistentMap (-as-map this) k v))
  (without [this k] (dissoc (-as-map this) k))

  IPersistentCollection
  (count [this] (count (-as-map this)))
  (cons [this o] (conj ^IPersistentMap (-as-map this) o))
  (empty [_] {})
  (equiv [this o] (= (-as-map this) o))

  Seqable
  (seq [this] (seq (-as-map this)))

  ;; A map carries metadata and goes transient. Elem holds no metadata of its
  ;; own — an element frozen out of the analysis never had any — so `meta` is
  ;; nil and `with-meta` falls out to a plain map, the same escape `assoc`
  ;; takes. Without these, (with-meta e {}) and (transient e) threw CCE.
  IMeta
  (meta [_] nil)

  IObj
  (withMeta [this m] (with-meta ^IPersistentMap (-as-map this) m))

  IEditableCollection
  (asTransient [this] (transient ^IPersistentMap (-as-map this)))

  Iterable
  (iterator [this] (.iterator ^Iterable (-as-map this)))

  ;; `hash` dispatches to IHashEq, NOT Object.hashCode — implementing only the
  ;; latter puts an Elem and its equal map in different buckets of any set.
  IHashEq
  (hasheq [this] (Util/hasheq (-as-map this)))

  java.util.Map
  (size [this] (count (-as-map this)))
  (isEmpty [this] (zero? (count (-as-map this))))
  (containsValue [this v] (.containsValue ^java.util.Map (-as-map this) v))
  (get [this k] (.valAt this k))
  (keySet [this] (.keySet ^java.util.Map (-as-map this)))
  (values [this] (.values ^java.util.Map (-as-map this)))
  (entrySet [this] (.entrySet ^java.util.Map (-as-map this)))
  (put [_ _ _] (throw (UnsupportedOperationException. "Elem is immutable")))
  (remove [_ _] (throw (UnsupportedOperationException. "Elem is immutable")))
  (putAll [_ _] (throw (UnsupportedOperationException. "Elem is immutable")))
  (clear [_] (throw (UnsupportedOperationException. "Elem is immutable")))

  Object
  ;; Delegating to the materialised map is deliberate, and it means `.equals`
  ;; is FALSE against a map holding Integer positions where `=` is true —
  ;; because raw-int columns rehydrate as long. That is not this type's
  ;; defect: `(.equals {:a (Integer. 700)} {:a (Long. 700)})` is false for two
  ;; ordinary Clojure maps too, measured. Routing through `Util/equiv` instead
  ;; was tried and reverted: it made `(.equals elem map)` true while
  ;; `(.equals map elem)` stayed false, an asymmetric equals, which breaks the
  ;; Object contract to paper over Clojure's own Integer/Long behaviour.
  ;; `=`, `hash` and `contains?` all work in both directions; use those.
  (equals [this o] (.equals ^Object (-as-map this) o))
  (hashCode [this] (.hashCode ^Object (-as-map this)))
  (toString [this] (str (-as-map this))))

(def default-dense-keys
  "The keys that earn a dense column, measured once over the whole corpus
  rather than per block -- a block holds too few elements for a density
  computed inside it to mean anything, and two blocks could disagree about
  their own layout.

  These are the thirteen keys present in at least half of 128,451 elements,
  which is the break-even against a sparse pair. The eleven that used to be
  here -- :context 49.7%, :from-var 43.7%, :to 34.4%, :fixed-arities 32.1%,
  :arity 28.5%, :defined-by and :...lint-as 20.4%, :ns 19.4%, :id 18.6%,
  :alias 17.1%, :meta 16.9% -- now fall to the sparse side, where they are
  charged per element that actually carries them."
  [:bucket :col :end-col :end-row :external? :from :name :name-col
   :name-end-col :name-end-row :name-row :row :uri])

(deftype ElemVec [^Block block ^int from ^int to]
  ;; A bucket, as a RANGE of handles rather than a vector of objects.
  ;;
  ;; The store held 129,146 Elem instances at 24 bytes -- 3.1 MiB, and the
  ;; largest single item left once the columns and the interner were packed.
  ;; They carry no state a handle does not: an Elem is a block reference plus
  ;; an int, and a bucket's handles are contiguous. So the bucket keeps the
  ;; range and mints an Elem when something actually asks for one.
  ;;
  ;; The trade is the same one the packed text table makes: retention becomes
  ;; allocation. Reading a bucket allocates one Elem per element touched,
  ;; against holding one per element that exists. That favours a store far
  ;; larger than the slice of it any query reads, which is this one.
  ;;
  ;; Read-only deliberately. No conj or assoc reaches a bucket outside
  ;; kondo's build path, which works in plain maps and never sees this type.
  ;; Counted and IPersistentCollection both declare count(); one body serves
  ;; both, and writing it twice is a ClassFormatError, not a warning.
  Counted
  Indexed
  (nth [_ i]
    (if (and (>= i 0) (< i (- to from)))
      (->Elem block (int (+ from i)))
      (throw (IndexOutOfBoundsException. (str i " of " (- to from))))))
  (nth [this i nf] (if (and (>= i 0) (< i (- to from))) (.nth this i) nf))

  Seqable
  (seq [_] (when (< from to) (map #(->Elem block (int %)) (range from to))))

  Sequential

  IPersistentCollection
  (count [_] (- to from))
  (cons [this o] (conj (vec (seq this)) o))
  (empty [_] [])
  (equiv [this o] (= (seq this) (seq o)))

  IReduceInit
  (reduce [_ f init]
    (loop [i from acc init]
      (if (or (>= i to) (reduced? acc))
        (unreduced acc)
        (recur (inc i) (f acc (->Elem block (int i)))))))

  Iterable
  ;; the hint has to sit on a binding, not the (or ...) form — on the form it
  ;; is dropped and every iteration reflects
  (iterator [this]
    (let [^Iterable xs (or (seq this) (list))]
      (.iterator xs)))

  IHashEq
  (hasheq [this] (Util/hasheq (seq this)))

  Object
  (equals [this o] (= (seq this) (seq o)))
  (hashCode [this] (.hashCode ^Object (vec (seq this))))
  (toString [this] (str (vec (seq this)))))

(defn ^:private raw-int
  "v as an int for a raw-int column, or the absent sentinel if it cannot be.

  A raw-int key is not guaranteed integral: `kondo/valid-element?` checks only
  the four name positions, and exempts java buckets entirely. An unguarded
  `(int v)` threw on nil, on a keyword, and on anything past int range -- inside
  the freeze future, which catches Throwable and logs, so ONE malformed element
  out of 128,000 silently disabled compaction for the whole session. Dropping
  the key costs that one lookup; aborting cost everything."
  [k v]
  (if (and (integer? v)
           (<= (long Integer/MIN_VALUE) (long v) (long Integer/MAX_VALUE))
           (not (== (long v) (long absent-int))))
    (int v)
    (do (when (some? v)
          (logger/warn "[element]" (str "dropping un-columnable " k " = " (pr-str v))))
        absent-int)))

(defn freeze-block
  "Freezes `els` into one `Block` over the shared `in`, and returns
  `[block elems]` where elem i is `=` to element i."
  ([^Interner in els] (freeze-block in els default-dense-keys))
  ([^Interner in els dense]
   (let [els   (vec els)
         n     (count els)
         dset  (set dense)
         cols  (into {} (map (fn [k] [k (if (raw-int-keys k)
                                          (int-array n absent-int)
                                          (int-array n))])) dense)
         hbuf  (HashMap.)
         vbuf  (HashMap.)]
     (dotimes [i n]
       (reduce-kv
         (fn [_ k v]
           (if (dset k)
             (aset ^ints (cols k) i
                   (if (raw-int-keys k)
                     (int (raw-int k v))
                     (int (intern! in v))))
             (let [^ArrayList hs (or (.get hbuf k) (let [a (ArrayList.)] (.put hbuf k a) a))
                   ^ArrayList vs (or (.get vbuf k) (let [a (ArrayList.)] (.put vbuf k a) a))]
               ;; sparse values are interned too — holding them directly cost
               ;; 6.2 MiB against 1.3 MiB for the arrays alone, the gap being
               ;; duplicate values the dense path already shared.
               (.add hs (int i)) (.add vs (int (intern! in v)))))
           nil)
         nil (nth els i)))
     (let [side  (persistent!
                   (reduce (fn [m k]
                             (let [^ArrayList hs (.get hbuf k)
                                   ^ArrayList vs (.get vbuf k)
                                   ha (int-array (.size hs))
                                   va (int-array (.size vs))]
                               (dotimes [j (.size hs)]
                                 (aset ^ints ha j (.intValue ^Integer (.get hs j)))
                                 (aset ^ints va j (.intValue ^Integer (.get vs j))))
                               (assoc! m k [ha va])))
                           (transient {}) (vec (.keySet hbuf))))
           block (->Block (int n) (vec dense) cols side in)]
       [block (->ElemVec block (int 0) (int n))]))))

(defn freeze-uri
  "Freezes one uri's `{bucket [element-map]}` into `{bucket [Elem]}` over the
  shared interner. This is the unit clojure-lsp actually replaces, so it is the
  unit that gets frozen — one block per uri, assoc'd into `:analysis` in place
  of the old one, leaving every other uri untouched."
  [^Interner in buckets]
  (let [order (vec (keys buckets))
        flat  (into [] (mapcat #(get buckets %)) order)
        [blk _] (freeze-block in flat)]
    (first
      (reduce (fn [[m ^long off] k]
                (let [c (count (get buckets k))]
                  [(assoc m k (->ElemVec blk (int off) (int (+ off c)))) (+ off c)]))
              [{} 0] order))))

(defn freeze-analysis
  "Freezes a whole `{uri {bucket [element-map]}}` into `{uri {bucket [Elem]}}`
  over ONE block, sliced per uri and bucket. Returns `[interner analysis]`.

  MEASURED, and this is why it is one block rather than one per uri: a block
  allocates an `int[]` per dense column, and an `int[]` costs a 16-byte header
  before it holds anything. One block per uri over 1,279 uris is 30,696 arrays
  averaging 97 elements each, and it measured 80.1 MiB — worse than the 62.2 MiB
  map-of-maps it replaces. One block for all 124,534 is 24 arrays and 17.8 MiB.

  The mutation seam is still the uri, but it does not need its own block: a uri
  whose analysis is replaced simply goes back to being plain maps in `:analysis`
  — which is what every path in `file_management` already produces — and the
  next compaction refreezes the lot in 362 ms. The overlay is the existing code."
  [analysis]
  (let [in    (interner)
        order (vec (keys analysis))
        flat  (into [] (mapcat (fn [uri] (mapcat val (get analysis uri)))) order)
        [blk _] (freeze-block in flat)]
    [in
     (first
       (reduce
         (fn [[m ^long off] uri]
           (let [buckets (get analysis uri)
                 [bs off'] (reduce
                             (fn [[bm ^long o] b]
                               (let [c (count (get buckets b))]
                                 ;; a handle range, not a copy and not a subvec:
                                 ;; the SubVector here retained its parent, and
                                 ;; the copy that replaced it retained 129,146
                                 ;; Elem objects at 24 bytes each
                                 [(assoc bm b (->ElemVec blk (int o) (int (+ o c))))
                                  (+ o c)]))
                             [{} off] (keys buckets))]
             [(assoc m uri bs) off']))
         [{} 0] order))]))

(defn first-under-cursor
  "The FIRST element whose name span contains [row col], stopping at the hit.

  Separate from `under-cursor` because it must short-circuit. The predecessor,
  `queries/find-first`, transduced with a reducing fn returning `(reduced x)`;
  replacing it with `(first (under-cursor ...))` scanned every element of every
  bucket on every hover, definition, completion and rename. That regression
  shipped and a reviewer caught it — the collecting form is not a superset of
  the searching one."
  [elems ^long row ^long col]
  (if (instance? Elem (first elems))
    (let [^Block b (.-store ^Elem (first elems))
          ^ints nr (get (.cols b) :name-row)
          ^ints nc (get (.cols b) :name-col)
          ^ints er (get (.cols b) :name-end-row)
          ^ints ec (get (.cols b) :name-end-col)]
      (reduce (fn [_ ^Elem e]
                (let [i (.-handle e) a (aget nr i)]
                  (when (and (not (== a absent-int))
                             (<= a row (aget er i))
                             (<= (aget nc i) col (aget ec i)))
                    (reduced e))))
              nil elems))
    (reduce (fn [_ {:keys [name-row name-col name-end-row name-end-col] :as e}]
              (when (and name-row
                         (<= (long name-row) row (long name-end-row))
                         (<= (long name-col) col (long name-end-col)))
                (reduced e)))
            nil elems)))

(defn under-cursor
  "The elements of `elems` whose name span contains [row col].

  This is the per-question form: four raw int columns are scanned by handle,
  no element is materialised and the interner is never consulted. The
  per-element form — destructuring four keys off each element in turn — is
  what `queries/xf-under-cursor` did, and defnet measured crossing a store
  boundary once per element at 4.6x the cost of crossing it once per question.

  Falls back to a plain predicate when handed maps, which is what a uri
  written since the last compaction holds. A uri is frozen atomically, so
  every element in one bucket vector has the same representation and the
  same block."
  [elems ^long row ^long col]
  (if (instance? Elem (first elems))
    (let [^Block b (.-store ^Elem (first elems))
          ^ints nr (get (.cols b) :name-row)
          ^ints nc (get (.cols b) :name-col)
          ^ints er (get (.cols b) :name-end-row)
          ^ints ec (get (.cols b) :name-end-col)]
      (into []
            (filter (fn [^Elem e]
                      (let [i (.-handle e)
                            a (aget nr i)]
                        (and (not (== a absent-int))
                             (<= a row (aget er i))
                             (<= (aget nc i) col (aget ec i))))))
            elems))
    (into []
          (filter (fn [{:keys [name-row name-col name-end-row name-end-col]}]
                    (and name-row
                         (<= (long name-row) row (long name-end-row))
                         (<= (long name-col) col (long name-end-col)))))
          elems)))
