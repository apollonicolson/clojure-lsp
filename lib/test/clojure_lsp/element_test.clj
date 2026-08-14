(ns clojure-lsp.element-test
  (:require
   [clojure-lsp.element :as element]
   [clojure.test :refer [deftest is testing]]))

(def ^:private els
  ;; :name and :bucket on every element (dense); :doc and :macro on one each
  ;; (sparse), which is the split the real corpus produces at 24/43.
  (into [{:bucket :var-definitions :name 'foo :uri "file:///a.clj"
          :row 1 :col 1 :doc "only here" :macro true}]
        (map (fn [i] {:bucket :var-usages :name (symbol (str "v" i))
                      :uri "file:///a.clj" :row i :col 1}))
        (range 1 50)))

(deftest freeze-round-trips
  (let [[_ elems] (element/freeze-block (element/interner) els)]
    (testing "every element is = to its original, both directions"
      (is (= (count els) (count elems)))
      (doseq [[orig e] (map vector els elems)]
        (is (= orig e))
        (is (= e orig))))
    (testing "keyword lookup and destructuring read straight from columns"
      (let [e (first elems)]
        (is (= 'foo (:name e)))
        (is (= :var-definitions (:bucket e)))
        (let [{:keys [name row doc]} e]
          (is (= ['foo 1 "only here"] [name row doc])))))
    (testing "absent keys are nil, and not-found is honoured"
      (let [e (second elems)]
        (is (nil? (:doc e)))
        (is (= ::missing (get e :doc ::missing)))
        (is (false? (contains? e :doc)))
        (is (true? (contains? e :name)))))
    (testing "sparse keys survive the parallel-array encoding"
      (is (= "only here" (:doc (first elems))))
      (is (true? (:macro (first elems)))))
    (testing "assoc falls out to a plain map — the query-template sites in queries.clj"
      (let [e (first elems)
            e' (assoc e :lang :clj)]
        (is (map? e'))
        (is (= :clj (:lang e')))
        (is (= 'foo (:name e')))
        (is (nil? (:lang e)) "the Elem itself is unchanged")))
    (testing "hashing matches the map it is equal to, so sets and map keys work"
      (let [e (first elems)]
        (is (= (hash (into {} e)) (hash e)))
        (is (contains? #{(into {} (first els))} e))))
    (testing "seq, keys and into all agree with the original"
      (let [e (first elems)]
        (is (= (into {} (first els)) (into {} e)))
        (is (= (set (keys (first els))) (set (keys e))))
        (is (= (count (first els)) (count e)))))))

(deftest per-uri-blocks
  (let [in (element/interner)
        a  {:var-definitions [{:bucket :var-definitions :name 'foo :uri "file:///a.clj"
                               :row 1 :col 1}]
            :var-usages      [{:bucket :var-usages :name 'bar :uri "file:///a.clj"
                               :row 2 :col 1 :to 'shared.ns}]}
        b  {:var-usages      [{:bucket :var-usages :name 'baz :uri "file:///b.clj"
                               :row 9 :col 3 :to 'shared.ns}]}
        fa (element/freeze-uri in a)
        after-a (element/text-size in)
        fb (element/freeze-uri in b)
        after-b (element/text-size in)]
    (testing "a frozen uri keeps its bucket shape and its contents"
      (is (= (set (keys a)) (set (keys fa))))
      (is (= (:var-definitions a) (:var-definitions fa)))
      (is (= (:var-usages a) (:var-usages fa)))
      (is (= (:var-usages b) (:var-usages fb))))
    (testing "blocks frozen separately share bytes through the one text table"
      ;; NOT identical? -- a packed table shares the byte run, not the object,
      ;; so each read reconstructs. Sharing is observable as one entry in the
      ;; table, not as one instance in the heap.
      (is (= (:to (first (:var-usages fa)))
             (:to (first (:var-usages fb)))))
      ;; block b introduces exactly two new byte runs -- 'baz and its uri.
      ;; 'shared.ns is already in the table, so a third would mean the second
      ;; block re-interned text the first had already packed.
      (is (= 2 (- after-b after-a))
          "the shared symbol is not re-interned by the second block"))
    (testing "replacing one uri leaves the other untouched — the whole point"
      (let [analysis {"file:///a.clj" fa "file:///b.clj" fb}
            b2 (element/freeze-uri in {:var-usages [{:bucket :var-usages :name 'quux
                                                     :uri "file:///b.clj" :row 1 :col 1}]})
            analysis' (assoc analysis "file:///b.clj" b2)]
        (is (identical? (get analysis "file:///a.clj")
                        (get analysis' "file:///a.clj")))
        (is (= 'quux (:name (first (:var-usages (get analysis' "file:///b.clj"))))))))))

(deftest freeze-analysis-round-trips
  (let [analysis {"file:///a.clj" {:var-usages (vec (take 30 els))}
                  "file:///b.clj" {:var-definitions (vec (drop 30 els))}}
        [_ frozen] (element/freeze-analysis analysis)]
    (testing "a whole analysis round-trips, uri by uri and bucket by bucket"
      (is (= (set (keys analysis)) (set (keys frozen))))
      (doseq [[uri buckets] analysis
              [bucket orig] buckets]
        (is (= orig (get-in frozen [uri bucket])))))))

(deftest under-cursor-agrees-frozen-and-not
  (let [raw (mapv (fn [i] {:bucket :var-usages :name (symbol (str "v" i))
                           :uri "file:///a.clj"
                           :name-row i :name-col 1 :name-end-row i :name-end-col 9})
                  (range 1 40))
        no-span (conj raw {:bucket :var-usages :name 'no-span :uri "file:///a.clj"})
        [_ frozen] (element/freeze-block (element/interner) no-span)
        naive (fn [els row col]
                (filterv (fn [{:keys [name-row name-col name-end-row name-end-col]}]
                           (and name-row (<= name-row row name-end-row)
                                (<= name-col col name-end-col)))
                         els))]
    (testing "the column scan matches the per-element predicate at every position"
      (doseq [row (range 0 42) col [0 1 5 9 10]]
        (is (= (naive no-span row col) (element/under-cursor frozen row col))
            (str "row " row " col " col))
        (is (= (naive no-span row col) (element/under-cursor no-span row col))
            (str "maps, row " row " col " col))))
    (testing "an element with no name span never matches"
      (is (empty? (filter #(= 'no-span (:name %)) (element/under-cursor frozen 1 1)))))))

(deftest first-under-cursor-short-circuits
  (let [raw (mapv (fn [i] {:bucket :var-usages :name (symbol (str "v" i)) :uri "file:///a.clj"
                           :name-row 1 :name-col 1 :name-end-row 1 :name-end-col 9})
                  (range 0 200))
        [_ frozen] (element/freeze-block (element/interner) raw)]
    (testing "returns the same element the collecting form would return first"
      (doseq [row [0 1 2] col [0 1 5 9 10]]
        (is (= (first (element/under-cursor frozen row col))
               (element/first-under-cursor frozen row col))
            (str row "," col))
        (is (= (first (element/under-cursor raw row col))
               (element/first-under-cursor raw row col))
            (str "maps " row "," col))))
    (testing "it stops at the hit rather than scanning the rest"
      ;; Every element matches, so a scanning implementation touches all 200.
      ;; The bound is one CHUNK, not one element: `map` yields a chunked seq
      ;; and `reduce` realises the whole 32-element chunk before `reduced`
      ;; takes effect. That is Clojure's chunking, not this function's — the
      ;; predecessor `find-first` transduced and behaved identically, and on
      ;; the real path `elems` is a vector, where `reduce` stops dead.
      (let [seen (atom 0)
            counted (map (fn [e] (swap! seen inc) e) raw)]
        (element/first-under-cursor counted 1 1)
        (is (<= @seen 32) (str "touched " @seen " of 200"))
        (is (< @seen 200) "did not short-circuit at all")))))

;; The three below exist because a reviewer executed the code and found what
;; reading it did not. Each fixture uses the shape that actually breaks.

(deftest equality-holds-against-integer-positions
  (testing "Integer positions — 146,711 of them in the real corpus — must still compare equal"
    (let [m {:bucket :var-usages :name 'a :uri "file:///a.clj"
             :name-row (Integer/valueOf 700) :name-col (Integer/valueOf 4)
             :name-end-row (Integer/valueOf 700) :name-end-col (Integer/valueOf 9)}
          [_ [e]] (element/freeze-block (element/interner) [m])]
      (is (= m e))
      (is (= e m))
      (is (= (hash m) (hash e)) "hash must agree so sets work")
      (is (contains? #{m} e) "must be findable in a Clojure set")
      ;; NOT asserted: (.equals m e). That is false between two ordinary
      ;; Clojure maps holding Integer vs Long — measured — so requiring it of
      ;; Elem would demand behaviour a plain map does not have.
      (is (= (.equals ^Object m e) (.equals ^Object m {:bucket :var-usages :name 'a
                                                      :uri "file:///a.clj"
                                                      :name-row 700 :name-col 4
                                                      :name-end-row 700 :name-end-col 9}))
          "Elem's .equals behaves exactly as the equivalent long-valued map's"))))

(deftest elem-is-callable
  (testing "a map is callable, and third-party linters receive elements"
    (let [[_ [e]] (element/freeze-block (element/interner)
                                        [{:bucket :locals :name 'x :name-row 1 :name-col 1
                                          :name-end-row 1 :name-end-col 2}])]
      (is (= 'x (e :name)))
      (is (= ::nope (e :absent ::nope)))
      (is (= ['x] (map e [:name]))))))

(deftest un-columnable-values-do-not-abort-the-freeze
  (testing "a bad raw-int value drops that key instead of killing compaction"
    ;; raw-int validation only applies where raw-int-keys overlaps the DENSE
    ;; set, which since the threshold moved to 0.5 is the eight positions --
    ;; :arity and :id are sparse now, and a sparse value is interned, where a
    ;; keyword is perfectly legal.
    (let [bad {:bucket :var-usages :name 'a :name-row 1 :name-col 1
               :name-end-row :many :name-end-col nil}
          [_ [e]] (element/freeze-block (element/interner) [bad])]
      (is (some? e) "the freeze survived")
      (is (= 'a (:name e)) "good keys still read")
      (is (nil? (:name-end-row e)) "a keyword in an int column is dropped, not fatal")
      (is (nil? (:name-end-col e)) "a nil in an int column is dropped, not fatal"))))

(deftest intern-does-not-collapse-a-vector-into-a-list
  (testing "java equality made [1 2] and (list 1 2) one id; the survivor's type won"
    (let [in (element/interner)
          [_ [a b]] (element/freeze-block
                      in [{:bucket :var-definitions :name 'a :name-row 1 :name-col 1
                           :name-end-row 1 :name-end-col 2 :arglist-strs (list "x" "y")}
                          {:bucket :var-definitions :name 'b :name-row 2 :name-col 1
                           :name-end-row 2 :name-end-col 2 :arglist-strs ["x" "y"]}])]
      (is (seq? (:arglist-strs a)) "a list must stay a list")
      (is (vector? (:arglist-strs b)) "a vector must stay a vector")
      (is (= ["x" "y" "z"] (conj (:arglist-strs b) "z")) "conj must append, not prepend"))))

(deftest elem-supports-meta-and-transient
  (let [[_ [e]] (element/freeze-block (element/interner)
                                      [{:bucket :locals :name 'x :name-row 1 :name-col 1
                                        :name-end-row 1 :name-end-col 2}])]
    (testing "with-meta falls out to a map, the same escape assoc takes"
      (is (nil? (meta e)))
      (is (= {:tagged true} (meta (with-meta e {:tagged true}))))
      (is (= 'x (:name (with-meta e {:tagged true})))))
    (testing "transient works rather than throwing"
      (is (= 'x (:name (persistent! (assoc! (transient e) :extra 1)))))
      (is (= 1 (:extra (persistent! (assoc! (transient e) :extra 1))))))))

(deftest freeze-does-not-pin-the-parent-vector
  (testing "buckets are copies, not subvecs, so evicting a uri can free the rest"
    (let [analysis (into {} (map (fn [i]
                                   [(str "file:///" i ".clj")
                                    {:var-usages [{:bucket :var-usages :name (symbol (str "v" i))
                                                   :name-row 1 :name-col 1
                                                   :name-end-row 1 :name-end-col 2}]}]))
                         (range 40))
          [_ frozen] (element/freeze-analysis analysis)
          one (get-in frozen ["file:///0.clj" :var-usages])]
      (is (not (instance? clojure.lang.APersistentVector$SubVector one))
          "a SubVector would retain the whole corpus vector")
      (is (= 1 (count one))))))

(deftest bucket-is-a-handle-range-not-a-vector-of-objects
  (let [ms (mapv (fn [i] {:bucket :var-usages :name (symbol (str "v" i))
                          :uri "file:///a.clj" :name-row i :name-col 1
                          :name-end-row i :name-end-col 4})
                 (range 1 60))
        [_ v] (element/freeze-block (element/interner) ms)]
    (testing "it answers the read surface the codebase actually uses on buckets"
      (is (= 59 (count v)))
      (is (= (first ms) (nth v 0)))
      (is (= (last ms) (last v)))
      (is (= ms (seq v)))
      (is (= ms v) "= against a real vector, both directions")
      (is (= v ms))
      (is (= (hash ms) (hash v)) "and hashes with it")
      (is (sequential? v))
      (is (false? (empty? v)))
      (is (= 59 (count (into [] v))))
      (is (= 59 (count (map :name v))))
      (is (= 3 (count (filter #(< (:name-row %) 4) v))))
      (is (= 59 (reduce (fn [n _] (inc n)) 0 v)) "reduce goes through IReduceInit"))
    (testing "reduce short-circuits on reduced"
      (is (= :hit (reduce (fn [_ e] (if (= 5 (:name-row e)) (reduced :hit) nil)) nil v))))
    (testing "out of range behaves like a vector"
      (is (= ::nf (nth v 999 ::nf)))
      (is (thrown? IndexOutOfBoundsException (nth v 999))))))

(deftest flat-collections-become-id-arrays
  (let [in (element/interner)
        e  (fn [v] {:bucket :var-definitions :name 'f :name-row 1 :name-col 1
                    :name-end-row 1 :name-end-col 2 :arglist-strs v})
        [_ [a b c d]] (element/freeze-block
                        in [(e ["x" "y"]) (e (list "x" "y")) (e #{"x" "y"}) (e ["x" "y"])])]
    (testing "kind survives, so a vector is not a list and a set is not either"
      (is (vector? (:arglist-strs a)))
      (is (seq? (:arglist-strs b)))
      (is (set? (:arglist-strs c)))
      (is (= ["x" "y" "z"] (conj (:arglist-strs a) "z")) "conj appends on a vector"))
    (testing "contents round-trip"
      (is (= ["x" "y"] (:arglist-strs a)))
      (is (= '("x" "y") (:arglist-strs b)))
      (is (= #{"x" "y"} (:arglist-strs c))))
    (testing "the strings inside go to the text table, and a repeat adds nothing"
      (is (= (:arglist-strs a) (:arglist-strs d)))
      (let [before (element/text-size in)]
        (element/freeze-block in [(e ["x" "y"])])
        (is (= before (element/text-size in))
            "re-freezing the same collection interns no new byte run")))
    (testing "a collection containing a map still boxes rather than corrupting"
      (let [[_ [m]] (element/freeze-block in [(e [{:nested true}])])]
        (is (= [{:nested true}] (:arglist-strs m)))))))

(deftest raw-columns-narrow-to-their-own-range
  (let [mk (fn [row col] {:bucket :var-usages :name 'v :uri "file:///a.clj"
                          :name-row row :name-col col
                          :name-end-row row :name-end-col (+ col 2)})]
    (testing "small positions round-trip through a narrowed column"
      (let [[_ es] (element/freeze-block (element/interner)
                                         [(mk 1 1) (mk 40 12) (mk 126 100)])]
        (is (= [1 40 126] (mapv :name-row es)))
        (is (= [1 12 100] (mapv :name-col es)))))
    (testing "a value past a byte forces the column wider, and still round-trips"
      (let [[_ es] (element/freeze-block (element/interner)
                                         [(mk 1 1) (mk 30000 4) (mk 126 7)])]
        (is (= [1 30000 126] (mapv :name-row es)))))
    (testing "a value past a short keeps the column at int"
      (let [[_ es] (element/freeze-block (element/interner)
                                         [(mk 1 1) (mk 2000000 4)])]
        (is (= [1 2000000] (mapv :name-row es)))))
    (testing "absent stays absent at every width"
      (doseq [big [10 30000 2000000]]
        (let [[_ [a b]] (element/freeze-block
                          (element/interner)
                          [(assoc (mk 1 1) :name-end-col nil) (mk big 2)])]
          (is (nil? (:name-end-col a)) (str "width for max " big))
          (is (= big (:name-row b))))))
    (testing "under-cursor still agrees with the predicate over a narrowed column"
      (let [ms [(mk 1 1) (mk 2 5) (mk 3 9)]
            [_ es] (element/freeze-block (element/interner) ms)]
        (doseq [row [0 1 2 3 4] col [0 1 3 5 9 12]]
          (is (= (filterv (fn [{:keys [name-row name-col name-end-row name-end-col]}]
                            (and name-row (<= name-row row name-end-row)
                                 (<= name-col col name-end-col)))
                          ms)
                 (element/under-cursor es row col))
              (str row "," col)))))))

(deftest filter-by-id-matches-the-predicate-it-replaces
  (let [mk (fn [nm] {:bucket :var-usages :name nm :uri "file:///a.clj"
                     :name-row 1 :name-col 1 :name-end-row 1 :name-end-col 2})
        ms (mapv mk '[foo bar baz foo qux bar])
        [_ es] (element/freeze-block (element/interner) ms)
        naive (fn [names] (filterv #(contains? names (:name %)) ms))]
    (testing "it selects exactly what the set-membership predicate selects"
      (doseq [names ['#{foo} '#{bar baz} '#{foo bar baz qux} '#{} '#{nope}]]
        (let [ids (element/value-ids es names)
              got (element/filter-by-id es :name ids)]
          (is (= (naive names)
                 (if (= ::element/not-columnar got) (naive names) got))
              (pr-str names)))))
    (testing "a name that was never interned yields no matches without scanning"
      (let [ids (element/value-ids es '#{never-seen})]
        (is (= #{::element/absent} ids))
        (is (= [] (element/filter-by-id es :name ids)))))
    (testing "plain maps fall back rather than pretending"
      (is (= ::element/not-columnar (element/filter-by-id ms :name #{1}))))
    (testing "a sparse key is not a dense column, so it falls back too"
      (is (= ::element/not-columnar (element/filter-by-id es :ns #{1}))))))

;; A bucket is an ElemVec — a handle range into ONE block — and that, not the
;; number of blocks that happen to exist, is what makes hoisting the columns
;; out of the scan loop sound. These pin the dispatch.

(deftest columnar-scans-dispatch-on-the-bucket-not-the-first-element
  (let [mk (fn [row nm] {:bucket :var-usages :name nm :uri "file:///a.clj"
                         :name-row row :name-col 1 :name-end-row row :name-end-col 9})
        in (element/interner)
        ;; two blocks whose :name-row columns narrow to DIFFERENT java types:
        ;; rows under 128 give byte[], rows over 32767 give int[]
        small (mapv #(mk % (symbol (str "s" %))) [1 2 3])
        big   (mapv #(mk % (symbol (str "b" %))) [100000 100001])
        [_ a] (element/freeze-block in small)
        [_ b] (element/freeze-block in big)
        naive (fn [els row col]
                (filterv (fn [{:keys [name-row name-col name-end-row name-end-col]}]
                           (and name-row (<= (long name-row) row (long name-end-row))
                                (<= (long name-col) col (long name-end-col))))
                         els))]
    (testing "each bucket alone takes the column scan and agrees with the predicate"
      (doseq [[bucket ms] [[a small] [b big]]
              row [0 1 2 3 100000 100001] col [0 1 5 9 10]]
        (is (= (naive ms row col) (element/under-cursor bucket row col))
            (str row "," col))))
    (testing "a concatenation ACROSS blocks is answered correctly, not from block one"
      ;; The predecessor dispatched on `(instance? Elem (first elems))`, read
      ;; the first element's block, and applied its byte[] column to handles
      ;; belonging to the second — reading the wrong row, or off the end.
      (let [both (concat (seq a) (seq b))
            ms   (into small big)]
        (doseq [row [0 1 2 3 100000 100001] col [0 1 5 9 10]]
          (is (= (naive ms row col) (element/under-cursor both row col))
              (str "mixed " row "," col))
          (is (= (first (naive ms row col)) (element/first-under-cursor both row col))
              (str "mixed first " row "," col)))))))

(deftest the-columnar-path-is-actually-taken
  ;; filter-by-id answers ::not-columnar when it declines, so a test that
  ;; accepts either answer proves nothing. These assert which branch ran.
  (let [mk (fn [nm] {:bucket :var-usages :name nm :uri "file:///a.clj"
                     :name-row 1 :name-col 1 :name-end-row 1 :name-end-col 2})
        ms (mapv mk '[foo bar baz foo])
        [_ es] (element/freeze-block (element/interner) ms)]
    (testing "a bucket resolves ids and filters by them"
      (let [ids (element/value-ids es '#{foo})]
        (is (some? ids) "value-ids declined an ElemVec")
        (is (= (filterv #(= 'foo (:name %)) ms) (element/filter-by-id es :name ids)))))
    (testing "seq'ing a bucket loses the block, and both scans decline"
      ;; why queries/xf-buckets-elems-matching holds the bucket rather than
      ;; calling seq on it: a seq of Elems has no block to read columns from
      (let [sq (seq es)]
        (is (nil? (element/value-ids sq '#{foo})))
        (is (= ::element/not-columnar (element/filter-by-id sq :name #{1})))
        ;; declining is not the same as being wrong
        (is (= (filterv #(= 1 (:name-row %)) ms) (element/under-cursor sq 1 1)))))))

(deftest filter-by-id-covers-sparse-columns
  ;; :to is on 34.4% of elements, so it is sparse — a pair of handle/value
  ;; arrays rather than a column. Matching it used to fall back to the
  ;; predicate, which reads the key with a binary search per element.
  (let [mk (fn [i to] (cond-> {:bucket :var-usages :name (symbol (str "v" i))
                               :uri "file:///a.clj" :name-row i :name-col 1
                               :name-end-row i :name-end-col 9}
                        to (assoc :to to)))
        ms (mapv (fn [i] (mk i (when (odd? i) (symbol (str "ns" (mod i 6))))))
                 (range 1 60))
        [_ es] (element/freeze-block (element/interner) ms)
        naive (fn [tos] (filterv #(contains? tos (:to %)) ms))]
    (testing "it selects what the predicate selects, and does not decline"
      (doseq [tos ['#{ns1} '#{ns1 ns3} '#{ns1 ns3 ns5} '#{ns0} '#{nope}]]
        (let [got (element/filter-by-id es :to (element/value-ids es tos))]
          (is (not= ::element/not-columnar got) (str "declined for " tos))
          (is (= (naive tos) got) (pr-str tos)))))
    (testing "elements that lack the key entirely are never matched"
      ;; the even ones carry no :to at all, and absence is not equality
      (is (every? odd? (map :name-row (element/filter-by-id
                                        es :to (element/value-ids es '#{ns1 ns3 ns5}))))))
    (testing "a bucket that is a slice sees only its own handles"
      (let [in (element/interner)
            frozen (element/freeze-uri in {:var-usages (subvec ms 0 20)
                                           :var-definitions (subvec ms 20 40)})
            b1 (:var-usages frozen)
            b2 (:var-definitions frozen)]
        (is (= (filterv #(contains? '#{ns1 ns3} (:to %)) (subvec ms 0 20))
               (element/filter-by-id b1 :to (element/value-ids b1 '#{ns1 ns3}))))
        (is (= (filterv #(contains? '#{ns1 ns3} (:to %)) (subvec ms 20 40))
               (element/filter-by-id b2 :to (element/value-ids b2 '#{ns1 ns3}))))))))
