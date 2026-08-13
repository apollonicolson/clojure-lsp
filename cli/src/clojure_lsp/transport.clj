(ns clojure-lsp.transport
  "An LSP server over defport's stdio transport, dispatching the same table.

  WHY THIS IS SMALL. defport's transport contract is four functions, and the
  server side of it is one: `(transport-start t handler)` where handler is
  `(fn [message] -> response-or-nil)`. None of defport's port/registry model
  is involved — that layer exists so one capability can be exposed over MCP,
  LSP and DAP at once, and clojure-lsp's capabilities are already a table.
  So the bridge is a handler that looks a method up in `ports/registry` and
  calls the row. Everything the table already guarantees — 43 of 47 methods,
  arity checked, specs resolved, every row proven to reach its handler — is
  reused verbatim.

  WHAT THIS IS NOT. jsonrpc4clj hands back a server object carrying outbound
  request correlation, trace-level state, log and trace channels, and a
  shutdown that drains in-flight work for ten seconds. This has none of that.
  It serves inbound requests and notifications only, which is enough to prove
  the transport and the table meet, and not enough to replace
  `run-lsp-io-server!`. `producer.clj`'s eight outbound methods and the four
  lifecycle methods that reach into the server object are the remaining work,
  and they are the reason the swap is a reimplementation rather than a
  substitution.

  Reachability note: loading this namespace is what makes defport — and so
  Cheshire — reachable in a native image. `cli/build.clj` carries
  --initialize-at-build-time=com.fasterxml.jackson for exactly that, measured
  against a probe before this file existed."
  (:require
   [clojure-lsp.logger :as logger]
   [clojure-lsp.ports :as ports]
   [defport.core :as dp]
   [defport.transports.stdio :as dp.stdio])
  (:import
   [java.util.concurrent.atomic AtomicLong]))

(set! *warn-on-reflection* true)

(def ^:private ^AtomicLong outbound-id (AtomicLong. 0))

(defn ^:private error-response [id code message]
  {:jsonrpc "2.0" :id id :error {:code code :message message}})

(defn ^:private dispatch
  "One JSON-RPC message against the table. Returns a response map for a
  request, nil for a notification — which is precisely what defport's
  transport handler contract asks for."
  [components {:keys [id method params] :as _msg}]
  (let [row (get ports/registry method)]
    (cond
      (nil? row)
      (when id (error-response id -32601 (str "Method not found: " method)))

      :else
      (try
        (let [f (ports/row-fn method row)
              r (f nil components params)
              ;; :eventually and :after-changes rows hand back a promise;
              ;; the transport wants a value, and blocking here is correct
              ;; because defport's stdio already dispatches off the read loop
              v (if (instance? java.util.concurrent.Future r) @r r)]
          (when id {:jsonrpc "2.0" :id id :result v}))
        (catch Throwable e
          (logger/error e (str "[transport] " method))
          (when id (error-response id -32603 "Internal error")))))))

(defn start!
  "Serve LSP over defport's stdio transport. Returns the transport so a
  caller can stop it.

  `components` is the same map `ports/registry` rows expect, so this shares
  the server's state rather than owning a copy of it."
  [components]
  (let [t (dp.stdio/create-stdio-transport {:framing :content-length
                                            :drain-on-exit? true})]
    (dp/transport-start t (fn [msg] (dispatch components msg)))
    t))

(defn stop! [t]
  (when t (dp/transport-stop t)))

(defn next-outbound-id
  "Ids for server->client requests. Present so the correlation work has an
  obvious home; nothing sends yet."
  ^long []
  (.incrementAndGet outbound-id))
