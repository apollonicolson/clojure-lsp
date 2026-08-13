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
    (testing "the hand-written remainder is only what touches the server or the process"
      ;; initialize builds capabilities and starts the liveness probe;
      ;; initialized sends a request back; exit calls System/exit; $/setTrace
      ;; reaches into the server object. Everything else is data.
      (is (= #{"initialize" "initialized" "exit" "$/setTrace"}
             (set (remove (set (keys ports/registry)) (disj live :default))))))))

(deftest every-row-is-complete
  (testing "no row can name a handler that does not resolve"
    (doseq [[method {:keys [handler kind exec]}] ports/registry]
      (is (var? handler) method)
      (is (ifn? @handler) method)
      (is (#{:request :notification} kind) method)
      (is (#{:eventually :after-changes :inline :future-logged} exec) method))))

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

(deftest every-row-actually-dispatches
  ;; The gap that let four broken rows and then a null-input NPE ship green:
  ;; nothing in this repo invoked a dispatched method. This calls every row's
  ;; installed function with a stub handler, so a row that throws before
  ;; reaching its handler fails here rather than in an editor.
  (let [called (atom #{})]
    (doseq [[method {:keys [kind threads handler] :as row}] ports/registry]
      (with-redefs-fn {handler (if (= :components threads)
                                 (fn [_] (swap! called conj method) {:ok true})
                                 (fn [_ _] (swap! called conj method) {:ok true}))}
        (fn []
          (let [mf (if (= :request kind)
                     jsonrpc.server/receive-request
                     jsonrpc.server/receive-notification)
                params {:text-document {:uri "file:///a.clj"} :position {:line 0 :character 0}}
                components {:db* (atom {}) :producer nil}]
            (is (nil? (try (let [r (mf method components params)]
                             (when (instance? java.util.concurrent.Future r) @r))
                           nil
                           (catch Throwable t
                             (str method " threw " (.getName (class t)) ": " (.getMessage t)))))
                method)))))
    (testing "and the handler was actually reached, not merely not-thrown"
      (is (= (set (keys ports/registry)) @called)
          (str "never reached: " (pr-str (remove @called (keys ports/registry))))))))
