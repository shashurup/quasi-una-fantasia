(ns ^:figwheel-hooks shashurup.quf.core
  (:use-macros
   [crate.def-macros :only [defpartial]])
  (:require
   [shashurup.quf.assistant :as assistant]
   [shashurup.quf.editor :as editor]
   [shashurup.quf.history :as history]
   [shashurup.quf.keymap :as keymap]
   [shashurup.quf.markup :as markup]
   [shashurup.quf.nrepl :as nrepl]
   [shashurup.quf.render :refer [render-reply render]]
   [shashurup.quf.utils :as u]
   [shashurup.quf.vars :as vars]
   [goog.dom :as gdom]
   [goog.dom.classlist :as gcls]
   [goog.events :as gevents]
   [goog.style :as gst]
   [crate.core :as crate]
   [clojure.string :as s]
   [cljs.pprint :as pp]))

(u/begin-module-load! :core)

(defonce app-state (atom {}))

(defonce cell-id (atom 0))

(defn new-cell-id []
  (swap! cell-id inc))

(defn get-app-element []
  (gdom/getElement "app"))

(defn get-cell-element [id]
  (gdom/getElement (str "cell-" id)))

(defn get-input-element [id]
  (gdom/getElement (str "expr-" id)))

(defn get-result-element [id]
  (gdom/getElement (str "result-" id)))

(defn get-out-element [id]
  (gdom/getElement (str "out-" id)))

(defn get-prompt-element [id]
  (gdom/getElement (str "prompt-" id)))

(defn get-id [el]
  (when-let [id (re-find #"\d+" (.-id el))]
    (js/parseInt id)))

(defn prompt [id ns]
  (str id "|" ns "=> "))

(defn get-location-param [name]
  (let [sp (js/URLSearchParams. (.-search (.-location js/window)))]
    (.get sp name)))

(defn set-location-param [subj name value]
  (let [url (js/URL. subj)]
    (.set (.-searchParams url) name value)
    (str url)))

(defn create-cell [id ns]
  (crate/html [:div.quf-cell {:id (str "cell-" id)}
               [:span.quf-prompt {:id (str "prompt-" id)} (prompt id ns)]
               [:div {:id (str "expr-" id)
                      :class "quf-input"
                      :spellcheck "false"
                      :contenteditable "true"}]
               [:div.quf-assistant {:id (str "assistant-" id)}
                [:div.quf-candidates {:id (str "cand-" id)}]
                [:div.quf-doc {:id (str "doc-" id)}]]
               [:div {:id (str "out-" id)}]
               [:div.quf-result {:id (str "result-" id)}]]))

(declare append-cell)

(defn insert-cell [dir el expr-text]
  (let [ns (nrepl/get-ns)]
    (if ns
      (let [id (new-cell-id)
            cell (create-cell id ns)
            keydown (keymap/keydown-handler-for id)]
        (condp = dir
          :before (gdom/insertSiblingBefore cell el)
          :after (gdom/insertSiblingAfter cell el)
          (gdom/appendChild (get-app-element) cell))
        (let [expr-input (get-input-element id)]
          (when (not-empty expr-text)
            (gdom/setTextContent expr-input expr-text))
          (doto expr-input
            (.focus)
            (editor/plug)
            (assistant/plug id)
            (.addEventListener "keydown" keydown))
          expr-input))
      (let [init-expr (if-let [ns (get-location-param "ns")]
                        (str "(do (ns " ns ") *ns*)")
                        "*ns*")]
        (nrepl/send-clone (fn [_]
                            (nrepl/send-eval init-expr
                                             #(when (:value %)
                                                (append-cell)))))))))

(defn append-cell [] (insert-cell nil nil nil))

(defn insert-cell-before
  "Insert a cell above."
  {:keymap/key :insert-cell-above}
  [before-id]
  (insert-cell :before (get-cell-element before-id) nil))

(defn insert-cell-after
  "Insert a cell below."
  {:keymap/key :insert-cell-below}
  [after-id]
  (insert-cell :after (get-cell-element after-id) nil))

(defn copy-cell-with-expr
  "Copy current cells input into a new cell below."
  {:keymap/key :copy-cell-with-expr}
  [cell-id]
  (insert-cell :after
               (get-cell-element cell-id)
               (gdom/getTextContent (get-input-element cell-id))))

(defn append-cell-with-expr
  "Copy current cells input into a new cell at the end."
  {:keymap/key :append-cell-with-expr}
  [cell-id]
  (insert-cell nil nil (.-textContent (get-input-element cell-id))))

(defn find-next-input-by-node [cell-node]
  (when-let [next (gdom/getNextElementSibling cell-node)]
    (when-let [target (gdom/getElementByClass "quf-input" next)]
      (if (gst/isElementShown target)
        target
        (find-next-input-by-node next)))))

(defn find-prev-input-by-node [cell-node]
  (when-let [prev (gdom/getPreviousElementSibling cell-node)]
    (when-let [target (gdom/getElementByClass "quf-input" prev)]
      (if (gst/isElementShown target)
        target
        (find-prev-input-by-node prev)))))

(defn find-next-input [id]
  (find-next-input-by-node (get-cell-element id)))

(defn find-prev-input [id]
  (find-prev-input-by-node (get-cell-element id)))

(defn find-parent-cell [node]
  (->> node
       u/parent-elements
       (filter #(gcls/contains % "quf-cell"))
       first))

(defn focus-next-cell
  "Move to the cell below."
  {:keymap/key :cell-below
   :keymap/global true}
  ([id]
   (if-let [el (find-next-input id)]
     (do (.focus el) el)
     (append-cell)))
  ([]
   (if-let [cell (find-parent-cell (.-anchorNode (js/getSelection)))]
     (when-let [el (find-next-input-by-node cell)]
       (do (.focus el) el))
     (append-cell))))

(defn focus-prev-cell
  "Move to the cell above."
  {:keymap/key :cell-above
   :keymap/global true}
  ([id]
   (if-let [el (find-prev-input id)]
     (do (.focus el) el)
     (insert-cell-before id)))
  ([]
   (if-let [cell (find-parent-cell (.-anchorNode (js/getSelection)))]
     (when-let [el (gdom/getElementByClass "quf-input" cell)]
       (let [el (if (gst/isElementShown el)
                  el
                  (find-prev-input-by-node cell))]
         (do (.focus el) el)))
     (insert-cell-before 1))))

(defn store-cell-exprs []
  (let [name (:ns @nrepl/state)]
    (when (not= name "user")
      (u/store-item "ns." name (->> (gdom/getElementsByClass "quf-input")
                                    (map #(.-textContent %))
                                    (remove empty?))))))

(defn delete-cell
  "Delete a cell."
  {:keymap/key :delete-cell}
  [id]
  (let [next-input (find-next-input id)
        prev-input (find-prev-input id)]
    (gdom/removeNode (get-cell-element id))
    (.requestIdleCallback js/window store-cell-exprs)
    (cond
      next-input (.focus next-input)
      prev-input (.focus prev-input)
      :else (append-cell))))

(defn delete-all
  "Delete all cells."
  {:keymap/key :delete-all}
  []
  (doall (->> (gdom/getElementsByClass "quf-cell")
              array-seq
              (map gdom/removeNode)))
  (.requestIdleCallback js/window store-cell-exprs)
  (append-cell))

(defn create-progress-bar [id]
  (let [handler-call (str "shashurup.quf.core.interrupt_eval(" id ")")]
    (crate/html [:div {:id (str "progress-" id)}
                 [:progress] " "
                 [:input {:type "button"
                          :value "Cancel"
                          :onclick handler-call}]])))

(defn create-cancel-events-button [id reply-id]
  (crate/html [:div {:id (str "events-" id)}
               [:input {:type "button"
                        :value "Cancel"
                        :onclick (u/gen-js-call
                                  #(nrepl/send-cancel-events reply-id))}]]))

(defn get-progress-element [id]
  (gdom/getElement (str "progress-" id)))

(defn remove-progress-bar [id]
  (gdom/removeNode (get-progress-element id)))

(defonce title (.-textContent (first (gdom/getElementsByTagName "title"))))

(defn update-title []
  (when-let [title-el (first (gdom/getElementsByTagName "title"))]
    (gdom/setTextContent title-el (str (:ns @nrepl/state) " - " title))))

(defn last-cell? [subj]
  (not (when-let [next (.-nextElementSibling subj)]
         (.contains (.-classList next) "quf-cell"))))

(defn handle-eval-reply-inner [id
                               expr
                               {:keys [x-data status] :as reply}
                               go-next]
  (let [cell (get-cell-element id)]
    (when (:expect-background-events status)
      (gdom/appendChild cell
                        (create-cancel-events-button id (:id reply))))
    (when (:no-more-background-events status)
      (gdom/removeNode (gdom/getElement (str "events-" id))))
    (render-reply id expr reply)
    (when (last-cell? cell)
       (.scrollIntoView cell false))
    (when (nrepl/terminated? status)
      (remove-progress-bar id)
      (.requestIdleCallback js/window update-title)
      (.requestIdleCallback js/window store-cell-exprs)
      (.dispatchEvent js/document (js/Event. "evalComplete"))
      (when (and go-next
                 (.hasChildNodes
                  (get-result-element id)))
        (let [next-id (get-id (focus-next-cell id))]
          (gdom/setTextContent (get-prompt-element next-id)
                               (prompt next-id (:ns @nrepl/state))))))))

(def impl-not-found-msg "implementation-not-found")

(declare resume-reply-queue!)

(defn handle-eval-reply [[id expr reply go-next]]
  (try
    (binding [u/not-found-hook #(throw (js/Error impl-not-found-msg))]
      (handle-eval-reply-inner id expr reply go-next)
      true)
    (catch :default e
      (if (= (ex-message e) impl-not-found-msg)
        (do 
          (. js/console debug "Reloading modules")
          (u/reload-client-modules (fn []
                                     (try
                                       (handle-eval-reply-inner id expr reply go-next)
                                       (finally (resume-reply-queue!)))))
          false)
        true))))

;; the idea behind the queue is an ability
;; to temporarily suspend nrepl reply queue processing
;; and resume it upon module reload completion
(defonce reply-queue (atom []))
(defonce reply-queue-active? (atom true))

(defn suspend-reply-queue []
  (reset! reply-queue-active? nil))

(defn process-replies! []
  (while (and @reply-queue-active? (not-empty @reply-queue))
    (when-not (handle-eval-reply (first @reply-queue))
      (suspend-reply-queue))
    (swap! reply-queue subvec 1)))

(defn push-reply! [subj]
  (swap! reply-queue conj subj)
  (process-replies!))

(defn resume-reply-queue! []
  (reset! reply-queue-active? true)
  (process-replies!))

(defn eval-cell
  "Evaluate cell expression and display a result."
  {:keymap/key :eval-cell}
  ([id] (eval-cell id true))
  ([id go-next]
   (doto (get-result-element id)
     (gdom/removeChildren)
     (gdom/appendChild (create-progress-bar id)))
   (doto (get-out-element id)
     (gdom/removeChildren))
   (let [expr (-> (get-input-element id)
                  vars/replace-client-vars
                  (s/replace \u00a0 " "))]
     (.requestIdleCallback js/window
                           #(history/log expr))
     (let [req-id (nrepl/send-eval expr
                                   #(push-reply! [id expr % go-next])
                                   (merge (vars/read-pending-updates!)
                                          u/eval-extra))]
       (swap! app-state assoc-in [:requests (str id)] req-id)))))

(defn eval-cell-and-stay
  "Evaluate cell expression, display a result and stay on the input field."
  {:keymap/key :eval-cell-and-stay}
  [id]
  (eval-cell id false))

(defn interrupt-eval [id]
  (nrepl/send-interrupt (get-in @app-state [:requests (str id)])))

(defn hide-all-but [subj]
  (let [hide (gcls/contains subj "quf-result-the-only")
        cell (.-parentElement subj)]
    (gcls/enable cell "the-only-element" hide)
    (doseq [el (.querySelectorAll js/document "div.quf-cell")]
      (when-not (identical? el cell)
        (set! (.-hidden el) hide)))))

(defn cycle-result-height
  "Cycles result height between full/medium/short"
  {:keymap/key :cycle-result-height}
  [id]
  (let [el (get-result-element id)]
    (u/cycle-style el ["" "quf-result-collapsed" "quf-result-the-only"])
    (hide-all-but el)))

(defn toggle-collapse-all-cells
  "Collapse/expand all cells"
  {:keymap/key :toggle-collapse-all-cells}
  [_]
  (let [results (.querySelectorAll js/document
                                   "div.quf-cell > div.quf-result")
        f (if (gcls/contains (first results) "quf-result-collapsed")
            gcls/remove
            gcls/add)]
    (doseq [el results]
      (f el "quf-result-collapsed"))))

(defn populate-cells [exprs]
  (let [last-input (last (gdom/getElementsByClass "quf-input"))]
    (if (empty? (s/trim (.-textContent last-input)))
      (do
        (gdom/setTextContent last-input (first exprs))
        (doseq [expr (rest exprs)] (insert-cell nil nil expr)))
      (doseq [expr exprs] (insert-cell nil nil expr)))))

(defn load-ns-dialog
  "Show stored namespace list dialog and populate cells."
  {:keymap/key :load-ns-dialog}
  []
  (let [dialog (crate/html [:dialog.ns-dialog
                            "Select a namespace"
                            [:select#ns-selector {:autofocus true}
                             (for [n (u/list-items "ns.")]
                               [:option n])]
                            [:button#ok-ns "Ok"]
                            [:button#cancel-ns "Cancel"]])]
    (.append (.-body js/document) dialog)
    (gevents/listen dialog "close" #(.remove dialog))
    (gevents/listen (gdom/getElement "ok-ns")
                    "click" #(let [choice (.-value (gdom/getElement "ns-selector"))]
                               (populate-cells (u/load-item "ns." choice))
                               (.close dialog)))
    (gevents/listen (gdom/getElement "cancel-ns")
                    "click" #(.close dialog))
    (.showModal dialog)))

(defmethod render :cells [subj]
  (let [exprs (if (symbol? subj)
                (u/load-item "ns." subj)
                (markup/top-level-forms (first subj)))]
    (populate-cells exprs)
    [:span.quf (str (count exprs) " cells loaded")]))

(defn new-tab
  "Open a new tab."
  {:keymap/key :new-tab}
  []
  (.open js/window (set-location-param (.-location js/window)
                                       "ns" (nrepl/get-ns))))

(defn show-checkboxes
  "Show checkboxes on cell's result items."
  {:keymap/key :show-checkboxes}
  [id]
  (when-let [container (gdom/getElementByClass "quf-container"
                                               (get-result-element id))]
    (gcls/add container "quf-visible-checks")))

(defn hide-input
  "Hide the prompt and the input field of the cell."
  {:keymap/key :hide-input}
  [id]
  (let [input (get-input-element id)
        prompt (.-previousElementSibling input)]
    (gst/setElementShown input false)
    (gst/setElementShown prompt false)
    (focus-next-cell id)))

(defonce startup-dummy
  (do
    (when (u/module? :theme)
      (u/load-module :theme))
    (keymap/init [(ns-interns 'shashurup.quf.core)
                  (ns-interns 'shashurup.quf.assistant)
                  (ns-interns 'shashurup.quf.editor)
                  (ns-interns 'shashurup.quf.vars)])
    (vars/push-server-updates! '*quota* u/quota)
    (gevents/listen js/window "load" (fn [_] (append-cell)))
    (.addEventListener js/window "keydown" (keymap/keydown-handler-for))
    (.addEventListener js/window
                       "beforeunload"
                       (fn [e]
                         (.preventDefault e)
                         (set! (.-returnValue e) true)))))

;; specify reload hook with ^:after-load metadata
(defn ^:after-load on-reload []
  ;; optionally touch your app-state to force rerendering depending on
  ;; your application
  ;; (swap! app-state update-in [:__figwheel_counter] inc)
)

(u/set-module-loaded!)
