(ns clojure-lsp.ports
  "The dispatch table for the regular part of the LSP surface.

  MEASURED, by parsing every `defmethod` in `server.clj`: 36 of its 47 bodies
  are the same five-slot shape — thread a value, transform it in, call a
  handler, coerce out, pick an executor — differing in nothing else. Those are
  data, and this is the data. The other 11 are lifecycle, document sync and the
  two clojure/*/log notifications; they stay hand-written in `server.clj`,
  which is also where a protocol library would leave them.

  The table is not a rewrite of those 36 bodies, it was GENERATED from them, so
  it cannot drift from the code it replaces by transcription. `covers-dispatch-table`
  in the tests pins that: the registry's method set must equal the multimethod's
  at runtime, so no method can be dropped silently."
  (:require
   [clojure-lsp.clojure-coercer :as clojure-coercer]
   [clojure-lsp.handlers :as handler]
   [clojure-lsp.logger :as logger]
   [clojure-lsp.shared :as shared]
   [jsonrpc4clj.coercer :as jsonrpc.coercer]
   [jsonrpc4clj.server :as jsonrpc.server]
   ;; required for its side effect: the fully-qualified :in/:out keywords in
   ;; the table name specs this namespace registers. Not referred to directly.
   [lsp4clj.coercer]
   [medley.core :as medley]
   [promesa.core :as p]
   [promesa.exec :as p.exec]))

(set! *warn-on-reflection* true)

(def ^:private normalize-uri shared/normalize-uri-from-client)

(defn ^:private normalize-doc-uri [params]
  (medley/update-existing-in params [:text-document :uri] normalize-uri))

;; Four rows need more than a keyword in :in. They are the four the generator
;; got WRONG: their threaded expression is itself a call, so "first qualified
;; call that is not conform-or-log" matched the transform and the real handler
;; was dropped into thin air. Naming them here is what makes the table able to
;; express them at all.

(defn ^:private normalize-dep-uri [params]
  (medley/update-existing params :uri normalize-uri))

(defn ^:private normalize-rename-files [params]
  (medley/update-existing params :files
                          (fn [files]
                            (mapv #(-> %
                                       (medley/update-existing :old-uri normalize-uri)
                                       (medley/update-existing :new-uri normalize-uri))
                                  files))))

;; server.clj's conform-or-log is a MACRO, so it can stamp each call site's
;; line into the log. A table has no call sites to stamp — the row is the
;; identity — so the method name goes in instead, which is the more useful
;; thing to see in a log anyway.
(defn ^:private conform-or-log [method spec value]
  (jsonrpc.coercer/conform-or-log
    (fn [& args] (logger/error (str "[" method "] ") args))
    spec
    value))

;; didChangeWatchedFiles conforms BEFORE its handler, not after, so the spec
;; cannot live in :out. Folding it into :in preserves the original order —
;; putting it in :out would coerce the handler's RETURN against a params spec.
(defn ^:private normalize-watched-files [method params]
  (->> (medley/update-existing params :changes
                               (fn [changes]
                                 (mapv #(medley/update-existing % :uri normalize-uri) changes)))
       (conform-or-log method :lsp4clj.coercer/did-change-watched-files-params)))

(def ^:private changes-executor (memoize p.exec/forkjoin-executor))

;; `eventually` and `after-changes` are macros in server.clj, so the table
;; carries their function equivalents instead — same promesa calls, callable
;; from a row rather than expanded at each call site.
(def ^:private executors
  {:eventually    (fn [f] (p/thread (f)))
   :after-changes (fn [f] (p/thread-call (changes-executor) (^:once fn* [] (f))))
   :inline        (fn [f] (f))
   ;; a notification that must not block the dispatch loop, and whose failure
   ;; would otherwise vanish: jsonrpc4clj swallows throwables from
   ;; notifications, so these log before rethrowing.
   :future-logged (fn [f] (future (try (f) (catch Throwable e (logger/error e) (throw e)))))})

(def registry
  {
   "callHierarchy/incomingCalls"              {:kind :request       :threads :params      :in nil                                :handler #'handler/call-hierarchy-incoming                :out :lsp4clj.coercer/call-hierarchy-incoming-calls-or-error :exec :eventually}
   "callHierarchy/outgoingCalls"              {:kind :request       :threads :params      :in nil                                :handler #'handler/call-hierarchy-outgoing                :out :lsp4clj.coercer/call-hierarchy-outgoing-calls-or-error :exec :eventually}
   "clojure/clojuredocs/raw"                  {:kind :request       :threads :params      :in nil                                :handler #'handler/clojuredocs-raw                        :out nil                                            :exec :eventually}
   "clojure/cursorInfo/raw"                   {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/cursor-info-raw                        :out nil                                            :exec :eventually}
   "clojure/dependencyContents"               {:kind :request       :threads :params      :in normalize-dep-uri                  :handler #'handler/dependency-contents                    :out :lsp4clj.coercer/uri                                   :exec :eventually}
   "clojure/serverInfo/raw"                   {:kind :request       :threads :components  :in nil                                :handler #'handler/server-info-raw                        :out nil                                            :exec :eventually}
   "clojure/workspace/projectTree/nodes"      {:kind :request       :threads :params      :in :clojure-lsp.clojure-coercer/project-tree-params :handler #'handler/project-tree-nodes    :out :clojure-lsp.clojure-coercer/project-tree-response     :exec :eventually}
   "codeLens/resolve"                         {:kind :request       :threads :params      :in nil                                :handler #'handler/code-lens-resolve                      :out :lsp4clj.coercer/code-lens-or-error                    :exec :eventually}
   "completionItem/resolve"                   {:kind :request       :threads :params      :in :lsp4clj.coercer/input.completion-item     :handler #'handler/completion-resolve-item                :out :lsp4clj.coercer/completion-item-or-error              :exec :eventually}
   "textDocument/codeAction"                  {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/code-actions                           :out :lsp4clj.coercer/code-actions-or-error                 :exec :after-changes}
   "textDocument/codeLens"                    {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/code-lens                              :out :lsp4clj.coercer/code-lenses-or-error                  :exec :after-changes}
   "textDocument/completion"                  {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/completion                             :out :lsp4clj.coercer/completion-items-or-error             :exec :eventually}
   "textDocument/declaration"                 {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/declaration                            :out :lsp4clj.coercer/location-or-error                     :exec :eventually}
   "textDocument/definition"                  {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/definition                             :out :lsp4clj.coercer/location-or-error                     :exec :eventually}
   "textDocument/documentHighlight"           {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/document-highlight                     :out :lsp4clj.coercer/document-highlights-or-error          :exec :after-changes}
   "textDocument/documentSymbol"              {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/document-symbol                        :out :lsp4clj.coercer/document-symbols-or-error             :exec :after-changes}
   "textDocument/foldingRange"                {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/folding-range                          :out :lsp4clj.coercer/folding-ranges-or-error               :exec :eventually}
   "textDocument/formatting"                  {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/formatting                             :out :lsp4clj.coercer/edits-or-error                        :exec :eventually}
   "textDocument/hover"                       {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/hover                                  :out :lsp4clj.coercer/hover-or-error                        :exec :eventually}
   "textDocument/implementation"              {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/implementation                         :out :lsp4clj.coercer/locations-or-error                    :exec :eventually}
   "textDocument/linkedEditingRange"          {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/linked-editing-ranges                  :out :lsp4clj.coercer/linked-editing-ranges-or-error        :exec :eventually}
   "textDocument/prepareCallHierarchy"        {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/prepare-call-hierarchy                 :out :lsp4clj.coercer/call-hierarchy-items-or-error         :exec :eventually}
   "textDocument/prepareRename"               {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/prepare-rename                         :out :lsp4clj.coercer/prepare-rename-or-error               :exec :after-changes}
   "textDocument/rangeFormatting"             {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/range-formatting                       :out :lsp4clj.coercer/edits-or-error                        :exec :after-changes}
   "textDocument/references"                  {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/references                             :out :lsp4clj.coercer/locations-or-error                    :exec :eventually}
   "textDocument/rename"                      {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/rename                                 :out :lsp4clj.coercer/workspace-edit-or-error               :exec :eventually}
   "textDocument/selectionRange"              {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/selection-range                        :out :lsp4clj.coercer/selection-ranges-response             :exec :eventually}
   "textDocument/semanticTokens/full"         {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/semantic-tokens-full                   :out :lsp4clj.coercer/semantic-tokens-or-error              :exec :after-changes}
   "textDocument/semanticTokens/range"        {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/semantic-tokens-range                  :out :lsp4clj.coercer/semantic-tokens-or-error              :exec :after-changes}
   "textDocument/signatureHelp"               {:kind :request       :threads :params      :in :doc-uri                           :handler #'handler/signature-help                         :out :lsp4clj.coercer/signature-help-or-error               :exec :eventually}
   "workspace/didChangeConfiguration"         {:kind :notification  :threads :params      :in nil                                :handler #'handler/did-change-configuration               :out nil                                            :exec :eventually}
   "workspace/didChangeWatchedFiles"          {:kind :notification  :threads :params      :in normalize-watched-files            :handler #'handler/did-change-watched-files               :out nil                                                    :exec :inline}
   "workspace/didRenameFiles"                 {:kind :notification  :threads :params      :in nil                                :handler #'handler/did-rename-files                       :out nil                                            :exec :eventually}
   "workspace/executeCommand"                 {:kind :request       :threads :params      :in nil                                :handler #'handler/execute-command                        :out :lsp4clj.coercer/any-or-error                          :exec :eventually}
   "workspace/symbol"                         {:kind :request       :threads :params      :in nil                                :handler #'handler/workspace-symbols                      :out :lsp4clj.coercer/workspace-symbols-or-error            :exec :eventually}
   "workspace/willRenameFiles"                {:kind :request       :threads :params      :in normalize-rename-files             :handler #'handler/will-rename-files                      :out :lsp4clj.coercer/workspace-edit-or-error               :exec :after-changes}
   ;; --------------------------------------------------------------------
   ;; Document sync and the log notifications. These were hand-written not
   ;; because they are irregular but because they are not ->>-threaded --
   ;; the generator classified on syntax, and (handler components (f params))
   ;; is the same five slots written differently. The three :future-logged
   ;; ones differ only in executor.
   ;; --------------------------------------------------------------------
   "textDocument/didOpen"
   {:kind :notification :threads :params :in :doc-uri :handler #'handler/did-open  :out nil :exec :inline}
   "textDocument/didChange"
   {:kind :notification :threads :params :in :doc-uri :handler #'handler/did-change :out nil :exec :inline}
   "textDocument/didClose"
   {:kind :notification :threads :params :in :doc-uri :handler #'handler/did-close  :out nil :exec :inline}
   "textDocument/didSave"
   {:kind :notification :threads :params :in :doc-uri :handler #'handler/did-save   :out nil :exec :future-logged}
   "clojure/serverInfo/log"
   {:kind :notification :threads :components :in nil  :handler #'handler/server-info-log :out nil :exec :future-logged}
   "clojure/cursorInfo/log"
   {:kind :notification :threads :params :in :doc-uri :handler #'handler/cursor-info-log :out nil :exec :future-logged}
   "shutdown"
   {:kind :request :threads :components :in nil :handler #'handler/shutdown :out nil :exec :inline}
  })

(defn ^:private arity
  "Smallest invoke arity of f, so a row's :in can be either (fn [params]) or
  (fn [method params]) — the latter needed only where the transform logs."
  [f]
  (->> (.getDeclaredMethods (class f))
       (filter #(= "invoke" (.getName ^java.lang.reflect.Method %)))
       (map #(count (.getParameterTypes ^java.lang.reflect.Method %)))
       (reduce min 99)))

(defn row-fn
  "The function a row installs. Public because the defport transport builds
  the same fn from the same row rather than duplicating the dispatch rules."
  [method {:keys [threads in handler out exec]}]
  {:pre [(var? handler)]}
  (let [run (get executors exec)]
    (fn [_ components params]
      (run (fn []
             ;; `handler` is a VAR, deref'd per call. Holding the function
             ;; instead deref'd it once at load, so redefining a handler at the
             ;; nREPL stopped taking effect — and this project ships an nREPL
             ;; dev environment for exactly that. `defmethod` bodies deref per
             ;; call; the table has to as well.
             (let [handler @handler
                   x (if (= :components threads) components params)
                   ;; nil FIRST. `arity` calls (.getDeclaredMethods (class f))
                   ;; and (class nil) is nil, so reaching that branch with no
                   ;; :in threw NPE before the handler ran — killing all 12
                   ;; rows that have no input transform, including every
                   ;; clojure/*/raw request. Nothing invoked a dispatched
                   ;; method in the unit tests, so it shipped green.
                   x (cond (nil? in)        x
                           (= :doc-uri in)  (normalize-doc-uri x)
                           (keyword? in)    (conform-or-log method in x)
                           (= 2 (arity in)) (in method x)
                           :else            (in x))
                   r (if (= :components threads) (handler x) (handler components x))]
               (if out (conform-or-log method out r) r)))))))

(defn install!
  "Registers every row on the jsonrpc4clj multimethods. Called for side effects
  at load; `.addMethod` rather than `defmethod` because the methods are data."
  []
  (doseq [[method {:keys [kind] :as row}] registry]
    (let [^clojure.lang.MultiFn mf (if (= :request kind)
                                     jsonrpc.server/receive-request
                                     jsonrpc.server/receive-notification)]
      (.addMethod mf method (row-fn method row)))))
