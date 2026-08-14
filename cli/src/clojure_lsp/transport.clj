(ns clojure-lsp.transport
  "An LSP server over defport's stdio transport, dispatching the same table.

  WHY THIS IS SMALL. defport's transport contract is four functions, and the
  server side of it is one: `(transport-start t handler)` where handler is
  `(fn [message] -> response-or-nil)`. None of defport's port/registry model
  is involved — that layer exists so one capability can be exposed over MCP,
  LSP and DAP at once, and clojure-lsp's capabilities are already a table. So
  the bridge looks a method up in `ports/registry` and calls the row.

  WHAT IT HAD TO ADD. Three things jsonrpc4clj does that defport's transport
  does not, each of which is protocol business rather than transport business:

  1. KEY CASE. defport parses with `(json/parse-string content true)` and
     writes with `(json/generate-string msg)`, so keys cross the wire
     verbatim. LSP is camelCase and clojure-lsp is kebab-case, and every
     handler that reads `:text-document` would have seen nil. Converted here,
     on exactly jsonrpc4clj's rule: `->kebab-case-keyword` in,
     `->camelCaseString` out with strings left alone.

  2. NOT BLOCKING THE READ LOOP. defport's stdio processes messages serially
     in one thread. `publish-workspace-edit` sends `workspace/applyEdit` and
     waits ten seconds for the client's reply — which can only arrive through
     that same thread. Blocking on a row's promise would deadlock the server
     on its own outbound request. So a promise-returning row writes its own
     response when it completes and the handler returns immediately. The
     `:inline` rows — didOpen, didChange, didClose, didChangeWatchedFiles,
     shutdown — still run on the read loop, in arrival order, which is what
     LSP document sync requires. The four lifecycle methods go off it too:
     `initialize` runs the project analysis, and the classpath scan inside it
     can ask the client a question and wait 1000 seconds for the reply.

  3. CORRELATION. A message with an id and no method is a reply to something
     this server sent. It goes to the promise waiting on it, not to the
     dispatch table.

  WHAT IS STILL MISSING. `$/logTrace` carries method names only, where
  jsonrpc4clj traces full bodies with timings. Cancellation of an inbound
  request ($/cancelRequest arriving for work in flight) is accepted and
  ignored; jsonrpc4clj cancels the promise."
  (:require
   [camel-snake-kebab.core :as csk]
   [camel-snake-kebab.extras :as cske]
   [clojure-lsp.logger :as logger]
   [clojure-lsp.ports :as ports]
   [clojure-lsp.wire :as wire]
   [defport.core :as dp]
   [defport.transports.stdio :as dp.stdio]
   [promesa.core :as p]
   [promesa.exec :as p.exec])
  (:import
   [java.util.concurrent ConcurrentHashMap Future]
   [java.util.concurrent.atomic AtomicLong]))

(set! *warn-on-reflection* true)

(defn ^:private kw->camel
  "Keywords become camelCase strings; strings are left alone, so a method name
  or an already-cased key survives. jsonrpc4clj's rule, copied because the two
  stacks have to put the same bytes on the wire."
  [k]
  (cond-> k (keyword? k) csk/->camelCaseString))

(defn ^:private in-keys [m] (cske/transform-keys csk/->kebab-case-keyword m))
(defn ^:private out-keys [m] (cske/transform-keys kw->camel m))

(defn ^:private error-body [id code message]
  {:jsonrpc "2.0" :id id :error {:code code :message message}})

(defn ^:private pending-key
  "The key a pending request is filed under.

  Cheshire parses a small JSON integer as an `Integer` and a large one as a
  `Long`, and `(.equals (Integer. 1) (Long. 1))` is FALSE — so a map keyed on
  the long this server minted never finds the reply the client sent back, and
  every outbound request times out after its full ten seconds with nothing
  logged anywhere. Every id this server mints is a number, so widening both
  sides is enough. A test calling `dispatch` with a hand-written map cannot
  see this; one that sends bytes cannot miss it."
  [id]
  (cond-> id (number? id) long))

(declare send!)

(defrecord DefportWire [transport ^ConcurrentHashMap pending ^AtomicLong id* trace* log-ch]
  wire/IWire
  (notify! [this method body]
    (send! this {:jsonrpc "2.0" :method method :params body})
    nil)

  (request! [this method body]
    ;; Returns the id alongside the promise because `await!` needs the id to
    ;; cancel, and a bare promise does not carry one.
    (let [id (.incrementAndGet id*)
          d (p/deferred)]
      (.put pending (pending-key id) d)
      (send! this {:jsonrpc "2.0" :id id :method method :params body})
      {:id id :promise d}))

  (await! [this {:keys [id promise]} timeout-ms timeout-val]
    (let [v (deref promise (long timeout-ms) ::timeout)]
      (if (identical? ::timeout v)
        (do
          (.remove pending (pending-key id))
          ;; the client may still answer; telling it not to bother is the
          ;; difference between a timeout and a leak
          (wire/notify! this "$/cancelRequest" {:id id})
          timeout-val)
        v)))

  (trace-level! [_ level] (reset! trace* (or level "off")) nil)
  (log-ch [_] log-ch)
  (shutdown! [_] (dp/transport-stop transport) nil)
  (guard [_ f] (dp.stdio/discarding-stdout (f))))

(defn ^:private send!
  "Encode and write. The only place a message leaves this server, so the only
  place that has to remember to camelCase.

  defport's `transport-send` is `(when-let [out-ch @output-ch] (>!! out-ch m))`
  and `output-ch` is not installed until `transport-start` runs — so a message
  sent before the read loop is up vanishes with no error. Production never hits
  that window, because the first thing this server sends is a response to
  something it read. A test that sends first does hit it, and it took three
  intermittent failures to see. Returning nil is now at least loud."
  [{:keys [transport]} msg]
  (or (dp/transport-send transport (out-keys msg))
      (do (logger/warn (str "[transport] dropped " (:method msg) " id " (:id msg)
                            ": no output channel, transport not started"))
          nil)))

(defn ^:private trace!
  [{:keys [trace*] :as w} direction method]
  (when-not (= "off" @trace*)
    (send! w {:jsonrpc "2.0" :method "$/logTrace"
              :params {:message (str direction " " method)}})))

(defn ^:private deliver-response!
  "A reply to a request this server sent. Returns true when it was ours.

  Completed on an executor rather than here. Resolving a promise runs its
  callbacks on the completing thread, and the completing thread here is the
  one reading stdin — a caller who chains onto the promise would stall the
  whole server. jsonrpc4clj hands this to an executor for the same reason and
  says so at `receive-response`; nothing in clojure-lsp chains today, which is
  exactly when it is cheap to get right.

  An error response REJECTS, matching jsonrpc4clj, so a caller sees a thrown
  ex-info rather than an error map that looks like a result."
  [{:keys [^ConcurrentHashMap pending]} {:keys [id error result]}]
  (if-let [d (.remove pending (pending-key id))]
    (do (p.exec/submit :default
                       (fn []
                         (if error
                           (p/reject d (ex-info "Received error response"
                                                {:id id :error error}))
                           (p/resolve d result))))
        true)
    false))

(defn ^:private settle!
  "Write the response for `id` — now if `r` is a value, later if it is a
  promise, never if it is a bare `future` (only `:future-logged` rows produce
  one, and every row using it is a notification)."
  [w method id r]
  (cond
    (p/promise? r)
    ;; a notification's promise still gets a handler, for the error alone. Two
    ;; rows are notifications with the `:eventually` executor —
    ;; didChangeConfiguration and didRenameFiles — and without this their
    ;; exceptions land in a promise nobody reads and are never seen.
    (p/handle r (fn [v e]
                  (cond
                    e (do (logger/error e (str "[transport] " method))
                          (when id (send! w (error-body id -32603 "Internal error"))))
                    id (send! w {:jsonrpc "2.0" :id id :result v}))))

    (instance? Future r) nil

    :else (when id (send! w {:jsonrpc "2.0" :id id :result r})))
  nil)

(defn ^:private run-row
  "Run one registry row and write whatever it produces.

  A row's executor decides where the work happens and therefore where the
  response is written from — `:inline` on this thread and in order,
  `:eventually` and `:after-changes` on completion of a promise."
  [w components method row id params]
  (let [r (try
            ((ports/row-fn method row) nil components params)
            (catch Throwable e
              (logger/error e (str "[transport] " method))
              ::failed))]
    (if (identical? ::failed r)
      (when id (send! w (error-body id -32603 "Internal error")))
      (settle! w method id r))
    nil))

(defn ^:private run-lifecycle
  "Run one of the four lifecycle methods, OFF the read loop.

  `initialize` is not a quick answer: it runs the whole project analysis, and
  `classpath/scan` inside it can ask the client a question through
  `window/showMessageRequest` and wait up to 1000 seconds for the reply — a
  reply only this loop can read. Running it here would deadlock the server on
  its own question, and only on the machines where the classpath lookup
  fails, which is not where anyone tests.

  Moving it off is free: LSP forbids the client sending anything else until
  `initialize` is answered, so there is no ordering to preserve."
  [w components method f id params]
  (settle! w method id (p/thread (f components params))))

(defn dispatch
  "One JSON-RPC message. Always returns nil: every response is written through
  `send!` so that encoding happens in exactly one place, and the transport's
  own response path is left unused."
  [w components raw]
  (let [{:keys [id method params] :as msg} (in-keys raw)]
    (cond
      ;; an id with no method is a reply, not a call
      (and id (not method))
      (do (when-not (deliver-response! w msg)
            (logger/warn (str "[transport] response for unknown id " id)))
          nil)

      :else
      (do
        (trace! w "received" method)
        (if-let [f (get (:lifecycle components) method)]
          (run-lifecycle w components method f id params)
          (if-let [row (get ports/registry method)]
            (run-row w components method row id params)
            (do
              ;; a notification for an unknown method is ignorable by spec; a
              ;; request is not
              (when id (send! w (error-body id -32601 (str "Method not found: " method))))
              nil)))))))

(defn stdio-wire
  "The wire, and the transport under it. Nothing is read until `start!`, which
  is what lets the components map — which holds this wire, through the
  producer — be built first.

  `:input-stream` and `:output-stream` default to stdin and stdout. They are
  options so a test can drive the real transport over a pipe rather than test
  a stub of it: every defect this bridge has had was invisible until something
  sent an actual message through it."
  [{:keys [trace-level log-ch input-stream output-stream]}]
  (->DefportWire
    (dp.stdio/create-stdio-transport {:framing :content-length
                                      :drain-on-exit? true
                                      :input-stream input-stream
                                      :output-stream output-stream})
    (ConcurrentHashMap.)
    (AtomicLong. 0)
    (atom (or trace-level "off"))
    log-ch))

(defn start!
  "Runs the read loop and returns a derefable that yields `:done`.

  BLOCKS until stdin closes, then delivers — the same contract as
  `jsonrpc4clj.server/start`, and `main/handle-action!` depends on it:
  `@(run-lsp-io-server! ...)` is compared against `:done` for the exit code.
  Returning nil instead made that deref throw AFTER the read loop had already
  ended, so nothing reached `System/exit` and the process sat there with its
  non-daemon threads. Which is exactly how a client shuts this server down —
  it closes stdin, it does not send `exit` — so the symptom was every
  integration client hanging on process exit, and the suite dying to its own
  15-minute watchdog with the LSP assertions all passing."
  [w components]
  (let [done (promise)]
    (try
      (dp/transport-start (:transport w) (fn [msg] (dispatch w components msg)))
      (finally
        (deliver done :done)))
    done))
