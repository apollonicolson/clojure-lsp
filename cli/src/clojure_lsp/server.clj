(ns clojure-lsp.server
  (:require
   [clojure-lsp.clojure-coercer :as clojure-coercer]
   [clojure-lsp.db :as db]
   [clojure-lsp.feature.command :as f.command]
   [clojure-lsp.feature.file-management :as f.file-management]
   [clojure-lsp.feature.semantic-tokens :as semantic-tokens]
   [clojure-lsp.feature.test-tree :as f.test-tree]
   [clojure-lsp.handlers :as handler]
   [clojure-lsp.logger :as logger]
   [clojure-lsp.nrepl :as nrepl]
   [clojure-lsp.ports :as ports]
   [clojure-lsp.producer :as producer]
   [clojure-lsp.settings :as settings]
   [clojure-lsp.shared :as shared]
   [clojure-lsp.startup :as startup]
   [clojure-lsp.transport :as transport]
   [clojure-lsp.wire :as wire]
   [clojure.core.async :as async]
   [jsonrpc4clj.coercer :as jsonrpc.coercer]
   [jsonrpc4clj.io-server :as jsonrpc.io-server]
   [jsonrpc4clj.liveness-probe :as jsonrpc.liveness-probe]
   [jsonrpc4clj.server :as jsonrpc.server]
   [lsp4clj.coercer :as coercer]
   [lsp4clj.lsp.requests :as lsp.requests]
   [medley.core :as medley]
   [taoensso.timbre :as timbre]
   [taoensso.timbre.appenders.community.otlp :as timbre.otlp])
  (:import
   [io.opentelemetry.sdk.autoconfigure AutoConfiguredOpenTelemetrySdk]
   [java.util.function Function]))

(set! *warn-on-reflection* true)

;; the regular 36 of the 47 dispatch methods live in ports/registry as data
(ports/install!)

(def diagnostics-debounce-ms 25)
(def change-debounce-ms 50)
(def watched-files-debounce-ms 1000)

(def known-files-pattern "**/*.{clj,cljs,cljc,cljd,edn,bb,clj_kondo}")

(def normalize-uri shared/normalize-uri-from-client)

(defn normalize-doc-uri [params]
  (medley/update-existing-in params [:text-document :uri] normalize-uri))

(defn log! [level args fmeta]
  (timbre/log! level :p args {:?line (:line fmeta)
                              :?file (:file fmeta)
                              :?ns-str (:ns-str fmeta)}))
(defn log-wrapper-fn
  [level & args]
  ;; NOTE: this does not do compile-time elision because the level isn't a constant.
  ;; We don't really care because we always log all levels.
  (timbre/log! level :p args))

(defmacro conform-or-log
  "Provides log function for conformation, while preserving line numbers."
  [spec value]
  (let [fmeta (assoc (meta &form)
                     :file *file*
                     :ns-str (str *ns*))]
    `(jsonrpc.coercer/conform-or-log
       (fn [& args#]
         (log! :error args# ~fmeta))
       ~spec
       ~value)))

(defn ^:private enhance-timbre-log-data [log-id db* data]
  (-> data
      (assoc :hostname_ "")
      (assoc-in [:context :log-id] log-id)
      (assoc-in [:context :hostname] (timbre/get-hostname))
      (assoc-in [:context :client-name] (-> @db* :client-info :name))
      (assoc-in [:context :client-version] (-> @db* :client-info :version))
      (assoc-in [:context :server-version] (shared/clojure-lsp-version))
      (assoc-in [:context :os-name] (System/getProperty "os.name"))
      (assoc-in [:context :os-version] (System/getProperty "os.version"))
      (assoc-in [:context :os-arch] (System/getProperty "os.arch"))
      (assoc-in [:context :project-root-uri] (:project-root-uri @db*))))

(defrecord TimbreLogger [db*]
  logger/ILogger
  (setup [this]
    (let [log-id (str (random-uuid))
          log-path (str (java.io.File/createTempFile "clojure-lsp." ".out"))]
      (timbre/merge-config! {:middleware [(partial enhance-timbre-log-data log-id db*)]
                             :appenders {:println {:enabled? false}
                                         :spit (timbre/spit-appender {:fname log-path})}})
      (timbre/handle-uncaught-jvm-exceptions!)
      (logger/set-logger! this)
      log-path))

  (set-log-path [_this log-path]
    (timbre/merge-config! {:appenders {:spit (timbre/spit-appender {:fname log-path})}}))
  (configure-otlp [_this otlp-config]
    (timbre/merge-config!
      {:appenders
       {:otlp (timbre.otlp/appender
                {:logger-provider
                 (-> (AutoConfiguredOpenTelemetrySdk/builder)
                     (.setResultAsGlobal)
                     (.addPropertiesCustomizer ^Function (constantly otlp-config))
                     (.build)
                     .getOpenTelemetrySdk
                     .getSdkLoggerProvider)})}}))

  (-info [_this fmeta arg1] (log! :info [arg1] fmeta))
  (-info [_this fmeta arg1 arg2] (log! :info [arg1 arg2] fmeta))
  (-info [_this fmeta arg1 arg2 arg3] (log! :info [arg1 arg2 arg3] fmeta))
  (-warn [_this fmeta arg1] (log! :warn [arg1] fmeta))
  (-warn [_this fmeta arg1 arg2] (log! :warn [arg1 arg2] fmeta))
  (-warn [_this fmeta arg1 arg2 arg3] (log! :warn [arg1 arg2 arg3] fmeta))
  (-error [_this fmeta arg1] (log! :error [arg1] fmeta))
  (-error [_this fmeta arg1 arg2] (log! :error [arg1 arg2] fmeta))
  (-error [_this fmeta arg1 arg2 arg3] (log! :error [arg1 arg2 arg3] fmeta))
  (-debug [_this fmeta arg1] (log! :debug [arg1] fmeta))
  (-debug [_this fmeta arg1 arg2] (log! :debug [arg1 arg2] fmeta))
  (-debug [_this fmeta arg1 arg2 arg3] (log! :debug [arg1 arg2 arg3] fmeta)))

;; Holds a `wire`, not a server object. The seven calls it makes are the seven
;; wire/IWire names, which is what lets the same producer serve either
;; jsonrpc4clj or defport without a second copy of these bodies.
(defrecord ^:private ClojureLspProducer
           [wire db*]
  producer/IProducer

  (publish-diagnostic [_this diagnostic]
    (wire/with-out-discarded wire
      (shared/logging-task
        :lsp/publish-diagnostics
        (some->> diagnostic
                 (conform-or-log ::coercer/publish-diagnostics-params)
                 (wire/notify! wire "textDocument/publishDiagnostics")))))

  (refresh-code-lens [_this]
    (wire/with-out-discarded wire
      (when (get-in @db* [:client-capabilities :workspace :code-lens :refresh-support])
        (wire/request! wire "workspace/codeLens/refresh" nil))))

  (publish-workspace-edit [_this edit]
    (wire/with-out-discarded wire
      (when-let [conformed (conform-or-log ::coercer/workspace-edit-params {:edit edit})]
        (let [request (wire/request! wire "workspace/applyEdit" conformed)
              response (wire/await! wire request 10e3 ::timeout)]
          (if (= ::timeout response)
            (logger/error ":apply-workspace-edit No response from client after 10 seconds while applying workspace-edit.")
            response)))))

  (show-document-request [_this document-request]
    (wire/with-out-discarded wire
      (when (get-in @db* [:client-capabilities :window :show-document])
        (shared/logging-task
          :lsp/show-document-request
          (some->> document-request
                   (conform-or-log ::coercer/show-document-request)
                   (wire/request! wire "window/showDocument"))))))

  (publish-progress [_this percentage message progress-token]
    (wire/with-out-discarded wire
      ;; ::coercer/notify-progress
      (->> (lsp.requests/work-done-progress percentage message progress-token)
           (wire/notify! wire "$/progress"))))

  (show-message-request [_this message type actions]
    (wire/with-out-discarded wire
      (when-let [conformed (conform-or-log ::coercer/show-message-request
                                           {:type    type
                                            :message message
                                            :actions actions})]
        (let [request (wire/request! wire "window/showMessageRequest" conformed)
              ;; High timeout as we probably want to wait some time for user input
              response (wire/await! wire request 10e5 ::timeout)]
          (when-not (= response ::timeout)
            (:title response))))))

  (show-message [_this message type extra]
    (wire/with-out-discarded wire
      (let [message-content {:message message
                             :type type
                             :extra extra}]
        (shared/logging-task
          :lsp/show-message
          (some->> message-content
                   (conform-or-log ::coercer/show-message)
                   (wire/notify! wire "window/showMessage"))))))

  (refresh-test-tree [_this uris]
    (async/thread
      (wire/with-out-discarded wire
        (let [db @db*]
          (when (some-> db :client-capabilities :experimental :test-tree)
            (shared/logging-task
              :lsp/refresh-test-tree
              (doseq [uri uris]
                (some->> (f.test-tree/tree uri db)
                         (conform-or-log ::clojure-coercer/publish-test-tree-params)
                         (wire/notify! wire "clojure/textDocument/testTree"))))))))))

;;;; clojure extra features

;;;; Document sync features

;; https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_synchronization

;;;; Workspace features

;; https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#workspaceFeatures

(defn capabilities [settings]
  (conform-or-log
    ::coercer/server-capabilities
    {:document-highlight-provider true
     :hover-provider true
     :declaration-provider true
     :implementation-provider true
     :signature-help-provider []
     :call-hierarchy-provider true
     :linked-editing-range-provider true
     :code-action-provider (vec (vals coercer/code-action-kind))
     :code-lens-provider true
     :references-provider true
     :rename-provider true
     :definition-provider true
     :document-formatting-provider ^Boolean (:document-formatting? settings)
     :document-range-formatting-provider ^Boolean (:document-range-formatting? settings)
     :document-symbol-provider true
     :workspace-symbol-provider true
     :workspace {:file-operations {:will-rename {:filters [{:scheme "file"
                                                            :pattern {:glob known-files-pattern
                                                                      :matches "file"}}]}
                                   :did-rename {:filters [{:scheme "file"
                                                           :pattern {:glob known-files-pattern
                                                                     :matches "file"}}]}}}
     :semantic-tokens-provider (when (or (not (contains? settings :semantic-tokens?))
                                         (:semantic-tokens? settings))
                                 {:token-types semantic-tokens/token-types-str
                                  :token-modifiers semantic-tokens/token-modifiers-str
                                  :range true
                                  :full true})
     :execute-command-provider f.command/available-commands
     :text-document-sync (:text-document-sync-kind settings)
     :completion-provider {:resolve-provider true :trigger-characters [":" "/"]}
     :folding-range-provider true
     :selection-range-provider true
     :experimental {:test-tree true
                    :project-tree true
                    :cursor-info true
                    :server-info true
                    :clojuredocs true}}))

;;;; Lifecycle messages

;; https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#lifeCycleMessages

(defn client-settings [params]
  (-> params
      :initialization-options
      (or {})
      (settings/clean-client-settings)))

(defn ^:private exit [wire]
  (shared/logging-task
    :lsp/exit
    (wire/shutdown! wire) ;; blocks, waiting up to 10s for previously received messages to be processed
    (shutdown-agents)
    (System/exit 0)))

;; The four lifecycle methods are written once, as plain functions of
;; (components, params), and registered twice: on jsonrpc4clj's multimethods
;; just below, and in `lifecycle` for the defport transport, which reads that
;; map off the components. They stay hand-written because each one reaches for
;; the wire itself, which is the one thing a ports/registry row cannot express.

(defn ^:private on-initialize [{:keys [db* wire] :as components} params]
  (logger/info startup/logger-tag "Initializing...")
  ;; TODO: According to the spec, we shouldn't process any other requests or
  ;; notifications until we've received this request. Furthermore, we shouldn't
  ;; send any requests or notifications (except for $/progress and a few others)
  ;; until after responding to this request. However, we start sending
  ;; diagnostics notifications during `handler/initialize`. This particular case
  ;; might be fixed by delaying `spawn-async-tasks!` until the end of this
  ;; method, or to `initialized`, but the more general case of being selective
  ;; about which messages are sent when probably needs to be handled in lsp4clj.
  ;; https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#initialize
  (handler/initialize components
                      (some-> (:root-uri params) normalize-uri)
                      (:capabilities params)
                      (client-settings params)
                      (:client-info params)
                      (some-> params :work-done-token str))
  (when-let [trace-level (:trace params)]
    (wire/trace-level! wire trace-level))
  (when-let [parent-process-id (:process-id params)]
    (jsonrpc.liveness-probe/start! parent-process-id log-wrapper-fn #(exit wire)))
  {:capabilities (capabilities (settings/all @db*))})

(defn ^:private on-initialized [{:keys [wire] :as components} _params]
  (when-let [register-capability (handler/initialized components known-files-pattern)]
    (wire/request! wire "client/registerCapability" register-capability))
  nil)

(defn ^:private on-exit [{:keys [wire]} _params]
  (exit wire))

(defn ^:private on-set-trace [{:keys [wire]} {:keys [value]}]
  (shared/logging-task
    :set-trace
    (wire/trace-level! wire value)))

(def ^:private lifecycle
  {"initialize"  on-initialize
   "initialized" on-initialized
   "exit"        on-exit
   "$/setTrace"  on-set-trace})

(defmethod jsonrpc.server/receive-request "initialize" [_ components params]
  (on-initialize components params))
(defmethod jsonrpc.server/receive-notification "initialized" [_ components params]
  (on-initialized components params))
(defmethod jsonrpc.server/receive-notification "exit" [_ components params]
  (on-exit components params))
(defmethod jsonrpc.server/receive-notification "$/setTrace" [_ components params]
  (on-set-trace components params))

(defn- spawn-async-loop! [task-name ch f]
  (async/thread
    (loop []
      (when-let [v (async/<!! ch)]
        (try
          (f v)
          (catch Exception e
            (logger/error e (format "Error during async task %s" task-name))))
        (recur)))))

(defn ^:private spawn-async-tasks!
  [{:keys [producer current-changes-chan diagnostics-chan
           watched-files-chan edits-chan] :as components}]
  (let [debounced-diags (shared/debounce-by diagnostics-chan diagnostics-debounce-ms :uri)
        debounced-changes (shared/debounce-by current-changes-chan change-debounce-ms :uri)
        debounced-watched-files (shared/debounce-all watched-files-chan watched-files-debounce-ms)]
    (spawn-async-loop!
      :edits edits-chan
      (fn [edit]
        (producer/publish-workspace-edit producer edit)))
    (spawn-async-loop!
      :diagnostics debounced-diags
      (fn [diagnostic]
        (producer/publish-diagnostic producer diagnostic)))
    (spawn-async-loop!
      :changes debounced-changes
      (fn [changes]
        (shared/logging-task
          :internal/analyze-file
          (f.file-management/analyze-changes changes components))))
    (spawn-async-loop!
      :watched-files debounced-watched-files
      (fn [watched-files]
        (shared/logging-task
          :internal/analyze-watched-files
          (f.file-management/analyze-watched-files! watched-files components))))))

(defn ^:private monitor-server-logs [log-ch]
  ;; NOTE: if this were moved to `initialize`, after timbre has been configured,
  ;; the server's startup logs and traces would appear in the regular log file
  ;; instead of the temp log file. We don't do this though because if anything
  ;; bad happened before `initialize`, we wouldn't get any logs.
  (async/go-loop []
    (when-let [log-args (async/<! log-ch)]
      (apply log-wrapper-fn log-args)
      (recur))))

(defn ^:private setup-dev-environment [db* components]
  ;; We don't have an ENV=development flag, so the next best indication that
  ;; we're in a development environment is whether we're able to start an nREPL.
  (when-let [nrepl-port (nrepl/setup-nrepl)]
    ;; Save the port in the db, so it can be reported in server-info.
    (swap! db* assoc :port nrepl-port)
    ;; Add components to db* so it's possible to manualy call funcstions
    ;; which expect specific components
    (swap! db* assoc-in [:dev :components] components)
    ;; In the development environment, make the db* atom available globally as
    ;; db/db*, so it can be inspected in the nREPL.
    (alter-var-root #'db/db* (constantly db*))))

(defn start-server!
  "Builds the components and hands control to `serve!`, which blocks until the
  input closes. `wire` is how the producer and the lifecycle methods talk back
  to the client; `serve!` is the read loop of whichever stack provided it."
  [wire serve! log-path]
  (let [db* (atom db/initial-db)
        timbre-logger (->TimbreLogger db*)
        log-path (if log-path
                   (do
                     (logger/setup timbre-logger)
                     (logger/set-log-path timbre-logger log-path)
                     log-path)
                   (logger/setup timbre-logger))
        _ (swap! db* assoc :log-path log-path)
        producer (ClojureLspProducer. wire db*)
        components {:db* db*
                    :logger timbre-logger
                    :producer producer
                    :wire wire
                    ;; read by the defport transport, which has no
                    ;; multimethods to install the four lifecycle methods on
                    :lifecycle lifecycle
                    :current-changes-chan (async/chan 1)
                    :diagnostics-chan (async/chan 1)
                    :watched-files-chan (async/chan 1)
                    :edits-chan (async/chan 1)}]
    (logger/info "[server]" "Starting server...")
    (monitor-server-logs (wire/log-ch wire))
    (setup-dev-environment db* components)
    (spawn-async-tasks! components)
    (serve! components)))

(def transport-env-var
  "Set to \"defport\" to serve over defport's stdio transport instead of
  jsonrpc4clj. Off by default: jsonrpc4clj is what every release has shipped
  and what the integration suite has always exercised, and the defport path
  trades a smaller stack for a trace implementation that carries method names
  only. Choosing it here rather than at build time is what lets the same
  binary be run both ways against the same suite."
  "CLOJURE_LSP_TRANSPORT")

(defn ^:private defport? []
  (= "defport" (System/getenv transport-env-var)))

(defn run-lsp-io-server! [trace-level log-path]
  (let [log-ch (async/chan (async/sliding-buffer 20))]
    (if (defport?)
      (let [w (transport/stdio-wire {:trace-level trace-level :log-ch log-ch})]
        (wire/with-out-discarded w
          (start-server! w #(transport/start! w %) log-path)))
      (jsonrpc.server/discarding-stdout
        (let [server (jsonrpc.io-server/stdio-server {:log-ch log-ch
                                                      :trace-ch log-ch
                                                      :trace-level trace-level})]
          (start-server! (wire/jsonrpc-wire server) #(jsonrpc.server/start server %) log-path))))))
