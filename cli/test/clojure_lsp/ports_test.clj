(ns clojure-lsp.ports-test
  (:require
   [clojure-lsp.ports :as ports]
   [clojure-lsp.server]
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [jsonrpc4clj.server :as jsonrpc.server]))

(deftest registry-is-served
  (let [live (into (set (keys (methods jsonrpc.server/receive-request)))
                   (keys (methods jsonrpc.server/receive-notification)))]
    (testing "every registry row is actually installed on the multimethod"
      (is (empty? (remove live (keys ports/registry)))))
    (testing "the whole protocol surface is still 47 methods after the cut"
      (is (= 47 (count (disj live :default)))))
    (testing "the hand-written remainder is lifecycle, sync and the log pair"
      (is (= #{"initialize" "initialized" "shutdown" "exit" "$/setTrace"
               "textDocument/didOpen" "textDocument/didChange"
               "textDocument/didSave" "textDocument/didClose"
               "clojure/serverInfo/log" "clojure/cursorInfo/log"}
             (set (remove (set (keys ports/registry)) (disj live :default))))))))

(deftest every-row-is-complete
  (testing "no row can name a handler that does not resolve"
    (doseq [[method {:keys [handler kind exec]}] ports/registry]
      (is (var? handler) method)
      (is (ifn? @handler) method)
      (is (#{:request :notification} kind) method)
      (is (#{:eventually :after-changes :inline} exec) method))))

;; The three assertions below exist because the generated table shipped four
;; broken rows and the original tests passed anyway. `(ifn? handler)` is not a
;; check — medley/update-existing is ifn?, and three rows had it sitting in the
;; :handler slot where the real handler should have been.

(deftest every-spec-resolves
  (testing "an :in or :out naming an unregistered spec conforms to nil silently"
    (doseq [[method {:keys [in out]}] ports/registry
            [slot spec] [[:in in] [:out out]]
            :when (and (keyword? spec) (namespace spec))]
      (is (some? (s/get-spec spec)) (str method " " slot " " spec)))))

(deftest every-handler-takes-its-arity
  (testing ":threads decides whether the handler is called with 1 or 2 args"
    (doseq [[method {:keys [threads handler]}] ports/registry]
      (let [want (if (= :components threads) 1 2)
            arities (->> (.getDeclaredMethods (class @handler))
                         (filter #(= "invoke" (.getName ^java.lang.reflect.Method %)))
                         (map #(count (.getParameterTypes ^java.lang.reflect.Method %)))
                         set)]
        (is (contains? arities want)
            (str method " needs arity " want ", handler has " (sort arities)))))))

(deftest handlers-come-from-handlers-ns
  (testing "a row whose handler is not a clojure-lsp handler is an extraction bug"
    (doseq [[method {:keys [handler]}] ports/registry]
      (is (some #(identical? handler %) (vals (ns-publics 'clojure-lsp.handlers)))
          (str method " handler is not from clojure-lsp.handlers")))))

(deftest kind-matches-where-it-landed
  (testing ":kind must match the multimethod the method is actually on"
    (doseq [[method {:keys [kind]}] ports/registry]
      (let [on-req (contains? (set (keys (methods jsonrpc.server/receive-request))) method)]
        (is (= (= :request kind) on-req) method)))))
