(ns clojure-lsp.transport-test
  "Drives the real defport transport over a pipe.

  Every defect this bridge has had — a nil `:in` that killed twelve methods, a
  key case that would have handed every handler nils — was invisible to a test
  that called `dispatch` directly, and visible the moment an actual framed
  message went through. So these send bytes."
  (:require
   [cheshire.core :as json]
   [clojure-lsp.handlers]
   [clojure-lsp.ports :as ports]
   [clojure-lsp.transport :as transport]
   [clojure-lsp.wire :as wire]
   [clojure.test :refer [deftest is testing]])
  (:import
   [java.io ByteArrayOutputStream PipedInputStream PipedOutputStream]))

(defn ^:private frame ^String [m]
  (let [b (.getBytes (json/generate-string m) "utf-8")]
    (str "Content-Length: " (alength b) "\r\n\r\n" (String. b "utf-8"))))

(defn ^:private read-frames
  "The framed messages in `s`. Content-Length counts BYTES; every payload here
  is ASCII, so counting characters is the same thing and the test stays short."
  [^String s]
  (loop [s s acc []]
    (if-let [[whole len] (re-find #"(?s)^Content-Length: (\d+)\r\n\r\n" s)]
      (let [n (Long/parseLong len)
            r (subs s (count whole))]
        (if (< (count r) n)
          acc
          (recur (subs r n) (conj acc (json/parse-string (subs r 0 n) true)))))
      acc)))

(defn ^:private with-transport
  "Runs the read loop over a pipe and calls `f` with a map of controls."
  [components f]
  (let [in-sink (PipedOutputStream.)
        in (PipedInputStream. in-sink 1024)
        out (ByteArrayOutputStream.)
        w (transport/stdio-wire {:input-stream in :output-stream out})
        loop-thread (Thread. #(transport/start! w (assoc components :wire w)))
        sent (fn [] (read-frames (.toString out "utf-8")))
        wait (fn [pred]
               ;; generous on purpose. A transport test measures ordering,
               ;; not latency, so the deadline only has to beat a loaded CI
               ;; box. It is NOT what fixed the three intermittent failures —
               ;; load was the first guess and it was wrong; the cause was the
               ;; send-before-start race the wait above closes.
               (let [deadline (+ (System/currentTimeMillis) 20000)]
                 (loop []
                   (let [ms (filterv pred (sent))]
                     (cond (seq ms) ms
                           (> (System/currentTimeMillis) deadline) nil
                           :else (do (Thread/sleep 10) (recur)))))))]
    (.start loop-thread)
    ;; transport-send drops on the floor until transport-start has installed
    ;; the output channel. Production never notices — the first thing out is a
    ;; response to something read — but a test that sends first raced it and
    ;; failed three assertions at random.
    (let [deadline (+ (System/currentTimeMillis) 20000)]
      (while (and (nil? @(:output-ch (:transport w)))
                  (< (System/currentTimeMillis) deadline))
        (Thread/sleep 5)))
    (try
      (f {:wire w
          :send! (fn [m] (.write in-sink (.getBytes (frame m) "utf-8")) (.flush in-sink))
          :sent sent
          :wait wait})
      (finally
        (.close in-sink)
        (.join loop-thread 5000)))))

(deftest wire-format-is-lsp-not-clojure
  (testing "camelCase on the wire arrives as kebab-case at the handler"
    ;; defport parses with (json/parse-string content true) and writes with
    ;; (json/generate-string msg): no case conversion either way. Without the
    ;; one this bridge adds, :text-document is nil in every handler that
    ;; reads it, and nothing throws — it just stops working.
    (let [seen (promise)]
      (with-redefs-fn {#'clojure-lsp.handlers/did-close (fn [_ params] (deliver seen params) nil)}
        (fn []
          (with-transport {:db* (atom {})}
            (fn [{:keys [send!]}]
              (send! {:jsonrpc "2.0" :method "textDocument/didClose"
                      :params {:textDocument {:uri "file:///a.clj"}}})
              (is (= {:text-document {:uri "file:///a.clj"}}
                     (deref seen 20000 ::timeout)))))))))

  (testing "kebab-case from the handler leaves as camelCase"
    (with-redefs-fn {#'clojure-lsp.handlers/shutdown (fn [_] {:some-key 1 :nested {:other-key 2}})}
      (fn []
        (with-transport {:db* (atom {})}
          (fn [{:keys [send! wait]}]
            (send! {:jsonrpc "2.0" :id 1 :method "shutdown" :params {}})
            (let [[m] (wait #(= 1 (:id %)))]
              (is (some? m) "no response arrived")
              (is (= {:someKey 1 :nested {:otherKey 2}} (:result m))))))))))

(deftest outbound-requests-are-correlated
  (with-transport {:db* (atom {})}
    (fn [{:keys [wire send! wait]}]
      (let [pending (wire/request! wire "workspace/applyEdit" {:edit {:document-changes []}})
            [sent] (wait #(= "workspace/applyEdit" (:method %)))]
        (testing "it goes out as a request with an id, camelCased"
          (is (some? sent))
          (is (= (:id pending) (:id sent)))
          (is (= {:edit {:documentChanges []}} (:params sent))))
        (testing "the reply reaches the waiter rather than the dispatch table"
          (send! {:jsonrpc "2.0" :id (:id pending) :result {:applied true}})
          (is (= {:applied true} (wire/await! wire pending 20000 ::timeout))))))))

(deftest a-slow-request-does-not-block-the-read-loop
  ;; defport's stdio runs the handler serially on the reading thread. If a
  ;; promise-returning row were awaited there, an outbound request could never
  ;; be answered — its reply is a message this same loop has to read. So the
  ;; async rows write their own response and the loop moves on.
  (let [gate (promise)]
    (with-redefs-fn {#'clojure-lsp.handlers/clojuredocs-raw
                     (fn [_ _] (deref gate 20000 ::timeout) {:slow true})
                     #'clojure-lsp.handlers/shutdown (fn [_] {:fast true})}
      (fn []
        (with-transport {:db* (atom {})}
          (fn [{:keys [send! wait sent]}]
            (send! {:jsonrpc "2.0" :id 100 :method "clojure/clojuredocs/raw" :params {}})
            (send! {:jsonrpc "2.0" :id 101 :method "shutdown" :params {}})
            (is (some? (wait #(= 101 (:id %))))
                "the inline request was still waiting behind the slow one")
            (is (empty? (filter #(= 100 (:id %)) (sent)))
                "the slow one answered before it was let go")
            (deliver gate :go)
            (is (some? (wait #(= 100 (:id %)))) "the slow one never answered")))))))

(deftest errors-stay-on-the-wire
  (with-transport {:db* (atom {})}
    (fn [{:keys [send! wait sent]}]
      (testing "an unknown method is -32601, not an exception"
        (send! {:jsonrpc "2.0" :id 20 :method "nope/nope" :params {}})
        (let [[m] (wait #(= 20 (:id %)))]
          (is (= -32601 (get-in m [:error :code])))))
      (testing "an unknown notification stays silent"
        (let [before (count (sent))]
          (send! {:jsonrpc "2.0" :method "nope/nope" :params {}})
          (Thread/sleep 200)
          (is (= before (count (sent))) "it answered a notification")))))
  (testing "a throwing handler becomes -32603 rather than escaping the loop"
    (with-redefs-fn {#'clojure-lsp.handlers/shutdown (fn [_] (throw (ex-info "boom" {})))}
      (fn []
        (with-transport {:db* (atom {})}
          (fn [{:keys [send! wait]}]
            (send! {:jsonrpc "2.0" :id 21 :method "shutdown" :params {}})
            (let [[m] (wait #(= 21 (:id %)))]
              (is (= -32603 (get-in m [:error :code]))))))))))

(deftest the-transport-reads-the-same-table-the-multimethods-do
  (is (pos? (count ports/registry)))
  (is (contains? ports/registry "textDocument/hover"))
  (is (every? #(contains? (get ports/registry %) :exec) (keys ports/registry))))

(deftest a-lifecycle-method-does-not-block-the-read-loop
  ;; `initialize` runs the whole project analysis, and the classpath scan
  ;; inside it can ask the client a question through window/showMessageRequest
  ;; and wait 1000 seconds for the answer — an answer only the read loop can
  ;; deliver. Running lifecycle inline deadlocks exactly there, and only where
  ;; the classpath lookup fails, which is not where anyone tests.
  (let [gate (promise)]
    (with-redefs-fn {#'clojure-lsp.handlers/shutdown (fn [_] {:fast true})}
      (fn []
        (with-transport {:db* (atom {})
                         :lifecycle {"initialize"
                                     (fn [_ _] (deref gate 20000 ::timeout) {:capabilities {}})}}
          (fn [{:keys [send! wait sent]}]
            (send! {:jsonrpc "2.0" :id 1 :method "initialize" :params {}})
            (send! {:jsonrpc "2.0" :id 2 :method "shutdown" :params {}})
            (is (some? (wait #(= 2 (:id %))))
                "the read loop was stuck inside initialize")
            (is (empty? (filter #(= 1 (:id %)) (sent)))
                "initialize answered before it was let go")
            (deliver gate :go)
            (is (some? (wait #(= 1 (:id %)))) "initialize never answered")))))))
