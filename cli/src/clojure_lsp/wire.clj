(ns clojure-lsp.wire
  "The seam between clojure-lsp and whatever speaks JSON-RPC for it.

  WHY IT EXISTS. `ClojureLspProducer` and the four lifecycle methods were the
  only things left holding a jsonrpc4clj server object, and they held it for
  seven operations: send a notification, send a request, wait on the reply,
  set the trace level, read the log channel, shut down, and run a body with
  stdout muted. That is a small enough surface to name, and naming it is what
  lets a second protocol stack — defport, which also speaks DAP and MCP —
  serve the same server without a second copy of the producer.

  It is deliberately not a general abstraction over JSON-RPC. It is exactly
  the seven calls clojure-lsp makes, and it would shrink if clojure-lsp made
  fewer."
  (:require
   [jsonrpc4clj.server :as jsonrpc.server]))

(set! *warn-on-reflection* true)

(defprotocol IWire
  (notify! [this method body]
    "Send a notification. Nothing comes back.")
  (request! [this method body]
    "Send a request. Returns a pending value for `await!`.")
  (await! [this pending timeout-ms timeout-val]
    "Wait for a pending request, cancelling it at the timeout.")
  (trace-level! [this level]
    "Set the JSON-RPC trace level: \"off\", \"messages\" or \"verbose\".")
  (log-ch [this]
    "The channel the stack logs to, which the server drains into timbre.")
  (shutdown! [this]
    "Stop, letting in-flight work finish.")
  (guard [this f]
    "Run `f` with writes to *out* discarded. Every byte on stdout that is not
    a framed message corrupts the stream, and `println` in a handler is the
    usual way that happens."))

(defrecord JsonrpcWire [server]
  IWire
  (notify! [_ method body] (jsonrpc.server/send-notification server method body))
  (request! [_ method body] (jsonrpc.server/send-request server method body))
  (await! [_ pending timeout-ms timeout-val]
    (jsonrpc.server/deref-or-cancel pending timeout-ms timeout-val))
  (trace-level! [_ level] (jsonrpc.server/set-trace-level server level))
  (log-ch [_] (:log-ch server))
  (shutdown! [_] (jsonrpc.server/shutdown server))
  (guard [_ f] (jsonrpc.server/discarding-stdout (f))))

(defmacro with-out-discarded
  "`guard` with a body instead of a thunk."
  [wire & body]
  `(guard ~wire (fn [] ~@body)))

(defn jsonrpc-wire
  "Wraps a jsonrpc4clj server. The server object is still needed for `start`,
  which is not part of the seam because only `start-server!` calls it."
  [server]
  (->JsonrpcWire server))
