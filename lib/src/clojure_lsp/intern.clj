(ns clojure-lsp.intern
  "A packed string table: every distinct string stored once, referred to by int.

  THE INDEX HOLDS NO STRINGS. That is the whole point and it is easy to lose.
  The obvious dedup is a HashMap<String,Integer>, which retains every string as
  a key and hands back exactly what the packing saved — and then charges a
  32-byte Node and a boxed Integer on top. Measured on clojure-lsp's own
  analysis, that shape cost 7.6 MiB for 33,838 values, 235 bytes each, for data
  whose median member is a symbol of about twelve characters.

  Here the only storage is `buf` (packed UTF-8) and `offs` (where each id
  starts). Lookup is an open-addressed `int[]` of hash -> id+1, and a candidate
  is confirmed by comparing bytes already in the buffer. Nothing outside those
  three arrays survives a call.

  IDS ARE STABLE AND MONOTONIC. Interning the same string always yields the
  same id, growth never renumbers, and `rehash!` moves only the index. That is
  what makes the table incremental: a re-analysed file appends whatever names
  are new and every id already written into a column stays valid. Ids are only
  invalidated by `remap`, which is the explicit generational GC below.

  Adapted from defnet's storage/intern.cljs, which measured 85.7 MB of JS
  strings against 14.5 MB packed for the same 601k names. The shape differs in
  one way that is not a preference: on the JVM a deftype's mutable fields are
  reachable only from its own method bodies, so the operations are a protocol
  implemented inside the type rather than functions reaching in from outside."
  (:import
   [java.nio.charset StandardCharsets]
   [java.util Arrays]))

(set! *warn-on-reflection* true)

(defprotocol ^:private ITable
  (-intern! [t s] "id for s, adding it if new")
  (-id-of   [t s] "id for s if present, else nil; never adds")
  (-str-of  [t id] "the string for id, or nil")
  (-size    [t])
  (-gen     [t])
  (-footprint [t]))

(defn ^:private fnv1a
  "FNV-1a over a byte range. A weak hash costs probe length, never
  correctness, because candidates are confirmed by comparing bytes."
  ^long [^bytes b ^long from ^long to]
  (loop [i from h (int -2128831035)]
    (if (< i to)
      (recur (inc i) (unchecked-int (* (bit-xor h (bit-and (aget b i) 0xff)) 16777619)))
      (long h))))

(defn ^:private grow-bytes ^bytes [^bytes a ^long need]
  (if (<= need (alength a))
    a
    (Arrays/copyOf a (int (loop [c (max 1024 (alength a))] (if (>= c need) c (* 2 c)))))))

(defn ^:private grow-ints ^ints [^ints a ^long need]
  (if (<= need (alength a))
    a
    (Arrays/copyOf a (int (loop [c (max 256 (alength a))] (if (>= c need) c (* 2 c)))))))

(defn ^:private range-eq?
  "Do the `len` bytes at `a-from` in `a` equal those at `b-from` in `b`?

  Args are untyped rather than ^long: a fn taking primitives is capped at four
  of them, and hinting three of five here made the whole namespace fail to
  compile. The loop below unboxes anyway."
  [^bytes a a-from ^bytes b b-from len]
  (loop [i 0]
    (cond (== i (long len)) true
          (not= (aget a (+ (long a-from) i)) (aget b (+ (long b-from) i))) false
          :else (recur (inc i)))))

(deftype StringTable [^:unsynchronized-mutable ^bytes buf
                      ^:unsynchronized-mutable ^long used
                      ^:unsynchronized-mutable ^ints offs
                      ^:unsynchronized-mutable ^long n
                      ^:unsynchronized-mutable ^ints slots
                      ^:unsynchronized-mutable ^long mask
                      ^long generation]
  ITable
  (-size [_] n)
  (-gen [_] generation)

  (-str-of [_ id]
    (when (and (>= (long id) 0) (< (long id) n))
      (let [from (aget offs (int id))
            to   (aget offs (int (inc (long id))))]
        (String. buf (int from) (int (- to from)) StandardCharsets/UTF_8))))

  (-intern! [this s]
    (let [enc (.getBytes ^String s StandardCharsets/UTF_8)
          len (alength enc)]
      ;; Stage the bytes at the tail so the comparison runs against them
      ;; without a second encode, then keep them only if the string is new.
      (set! buf (grow-bytes buf (+ used len)))
      (System/arraycopy enc 0 buf (int used) len)
      (let [at used
            h  (fnv1a buf at (+ at len))]
        (loop [i (bit-and h mask)]
          (let [slot (aget slots (int i))]
            (if (zero? slot)
              (let [id n]
                (set! offs (grow-ints offs (+ id 2)))
                (set! used (+ at len))
                (aset offs (int (inc id)) (int (+ at len)))
                (aset slots (int i) (int (inc id)))
                (set! n (inc id))
                ;; Half-full is a TERMINATION guarantee, not just a probe-length
                ;; one: the loop above ends only because a free slot is certain
                ;; to exist. Without it a full table spins forever.
                (when (> (* 2 n) (alength slots))
                  (let [cap (* 2 (alength slots))
                        ns' (int-array cap)
                        m'  (dec cap)]
                    (dotimes [k n]
                      (let [hh (fnv1a buf (aget offs k) (aget offs (inc k)))]
                        (loop [j (bit-and hh m')]
                          (if (zero? (aget ns' (int j)))
                            (aset ns' (int j) (int (inc k)))
                            (recur (bit-and (inc j) m'))))))
                    ;; ids and bytes untouched — only the index moves, which is
                    ;; what keeps ids stable across growth
                    (set! slots ns')
                    (set! mask (long m'))))
                id)
              (let [id (dec slot)
                    from (aget offs id)
                    to   (aget offs (inc id))]
                (if (and (== (- to from) len) (range-eq? buf from buf at len))
                  id
                  (recur (bit-and (inc i) mask))))))))))

  (-id-of [_ s]
    (let [enc (.getBytes ^String s StandardCharsets/UTF_8)
          len (alength enc)
          h   (fnv1a enc 0 len)]
      (loop [i (bit-and h mask)]
        (let [slot (aget slots (int i))]
          (if (zero? slot)
            nil
            (let [id (dec slot)
                  from (aget offs id)
                  to   (aget offs (inc id))]
              (if (and (== (- to from) len) (range-eq? buf from enc 0 len))
                id
                (recur (bit-and (inc i) mask)))))))))

  (-footprint [_]
    {:packed-bytes (alength buf)
     :offsets      (* 4 (alength offs))
     :index        (* 4 (alength slots))
     :distinct     n
     :generation   generation})

  Object
  (toString [_] (str "#StringTable{:n " n ", :bytes " used ", :gen " generation "}")))

(defn table
  "An empty table. `generation` distinguishes id-spaces across a remap; an id
  carried over a generation boundary is meaningless, and the number is how a
  caller detects that rather than silently reading the wrong name."
  (^StringTable [] (table 0))
  (^StringTable [^long generation]
   (StringTable. (byte-array 1024) 0 (int-array 256) 0 (int-array 1024) 1023 generation)))

(defn intern!  ^long [t s]  (long (-intern! t s)))
(defn id-of          [t s]  (-id-of t s))
(defn str-of  ^String [t id] (-str-of t id))
(defn size     ^long [t]    (long (-size t)))
(defn generation ^long [t]  (long (-gen t)))
(defn footprint      [t]    (-footprint t))

(defn remap
  "Generational GC. Builds a fresh table holding only the ids in `live` and
  returns `[table id->id']`, forwarding every survivor to its new id.

  This is the ONLY operation that invalidates an id, which is why it hands back
  a forwarding map rather than mutating in place: the caller has to rewrite
  every column holding one, in the same pass, and move to the new generation. A
  table that is only appended to never needs this — it is for when enough files
  have been closed that the dead names are worth reclaiming."
  [t live]
  (let [t' (table (inc (generation t)))
        fwd (persistent!
              (reduce (fn [m id]
                        (if-let [s (str-of t id)]
                          (assoc! m id (intern! t' s))
                          m))
                      (transient {})
                      live))]
    [t' fwd]))
