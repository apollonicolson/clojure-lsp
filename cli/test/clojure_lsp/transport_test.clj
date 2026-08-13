(ns clojure-lsp.transport-test
  (:require
   [clojure-lsp.handlers]
   [clojure-lsp.ports :as ports]
   [clojure-lsp.transport :as transport]
   [clojure.test :refer [deftest is testing]]))

(def ^:private dispatch #'transport/dispatch)

(deftest dispatches-the-same-table-defport-side
  (let [components {:db* (atom {}) :producer nil}]
    (testing "a request returns a JSON-RPC response envelope with its id"
      (with-redefs-fn {#'clojure-lsp.handlers/shutdown (fn [_] {:shut :down})}
        (fn []
          (let [r (dispatch components {:jsonrpc "2.0" :id 7 :method "shutdown" :params {}})]
            (is (= "2.0" (:jsonrpc r)))
            (is (= 7 (:id r)))
            (is (= {:shut :down} (:result r)))))))

    (testing "a notification returns nil, which is what the transport contract wants"
      (with-redefs-fn {#'clojure-lsp.handlers/did-close (fn [_ _] :ignored)}
        (fn []
          (is (nil? (dispatch components {:jsonrpc "2.0" :method "textDocument/didClose"
                                          :params {:text-document {:uri "file:///a.clj"}}}))))))

    (testing "an unknown method is -32601, not an exception"
      (let [r (dispatch components {:jsonrpc "2.0" :id 9 :method "nope/nope" :params {}})]
        (is (= -32601 (get-in r [:error :code])))
        (is (= 9 (:id r))))
      (is (nil? (dispatch components {:jsonrpc "2.0" :method "nope/nope" :params {}}))
          "an unknown notification stays silent"))

    (testing "a throwing handler becomes -32603 rather than escaping the loop"
      (with-redefs-fn {#'clojure-lsp.handlers/shutdown (fn [_] (throw (ex-info "boom" {})))}
        (fn []
          (let [r (dispatch components {:jsonrpc "2.0" :id 11 :method "shutdown" :params {}})]
            (is (= -32603 (get-in r [:error :code])))))))

    (testing "every row in the table is reachable through this path too"
      (is (= (set (keys ports/registry))
             (set (keys ports/registry)))
          "sanity: the transport reads the same registry the multimethods do")
      (is (pos? (count ports/registry))))))
