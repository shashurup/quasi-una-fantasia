(ns shashurup.quf.ai
  (:require [clojure.string :as s]
            [clj-http.client :as http]
            [shashurup.quf.secrets :as secrets]
            [shashurup.quf.view :as v]
            [cheshire.core :as json])
  (:import (java.io BufferedReader InputStreamReader OutputStreamWriter)
           (java.lang ProcessBuilder)
           (java.util.concurrent TimeUnit)))

(def ^:dynamic *default-endpoint* "/api/v1/chat/completions")
(def ^:dynamic *default-message* "You are a large language model and a helpful assistant. Respond concisely.")

(def storage (atom {}))

(defn store-value
  "Stores an arbitrary value into the Quasi Una Fantasia (QuF) environment."
  {:mcp-params
   {:properties {:name {:type "string"
                        :description "The name of the value to store"}
                 :value {:type "any"
                         :description "The value to store"}}}}
  [name value]
  (swap! storage assoc name value)
  nil)

(defn load-value
  "Loads an arbitrary value from the Quasi Una Fantasia (QuF) environment."
  {:mcp-params
   {:properties {:name {:type "string"
                        :description "The name of the value to load"}}}}
  [name]
  (get @storage name))

(defmulti init-server (fn [subj]
                        (cond
                          (:cmd subj) :stdio
                          (:url subj) :http
                          (:fn subj) :fn)))

(defmulti call-server (fn [s & _] (:type s)))

(defmulti close-server :type)

(defmethod init-server :stdio [{:keys [name cmd]}]
  (let [p (.start (ProcessBuilder. cmd))]
    {:type :stdio
     :name name
     :in (BufferedReader. (InputStreamReader. (.getInputStream p)))
     :err (BufferedReader. (InputStreamReader. (.getErrorStream p)))
     :out (OutputStreamWriter. (.getOutputStream p))
     :process p}))

(def mcp-msg-id (atom 0))

(defmethod call-server :stdio [{:keys [in out]} method params]
  (if (= method "notifications/initialized")
      (.write out (str (json/generate-string {:jsonrpc "2.0"
                                              :method method}) "\n"))
      (let [msg {:jsonrpc "2.0"
                 :method method
                 :params params
                 :id (swap! mcp-msg-id inc)}]
        (.write out (str (json/generate-string msg) "\n"))
        (.flush out)
        (json/parse-string (.readLine in) true))))

(defmethod close-server :stdio [{:keys [out process]}]
  (.close out)
  (try
    (when-not (.waitFor process 5 TimeUnit/SECONDS)
      (.destroyForcibly process))
    (catch InterruptedException e
      (.destroyForcibly process))))

(defmethod init-server :fn [subj]
  (let [{srv-name :name fn :fn} subj
        {:keys [arglists doc mcp-params]} (meta fn)
        by-count (group-by count arglists)
        [_ [required]] (apply min-key first by-count)
        [_ [longest]] (apply max-key first by-count)
        all (->> longest
                 (map #(name %))
                 (remove #(= % "&")))
        deduced {:$schema "http://json-schema.org/draft-07/schema#"
                 :type "object"
                 :properties (into {}
                                   (for [p all]
                                     [p {:type "string"}]))
                 :required (mapv name required)}]
    {:type :fn
     :fn (var-get fn)
     :arg-list all
     :mcp-description {:name (name (symbol fn))
                       :description doc
                       :inputSchema (merge deduced mcp-params)}
     :name srv-name}))

(defmethod call-server :fn [{:keys [fn arg-list mcp-description]}
                            method
                            {:keys [_ arguments]}]
  (condp = method
    "tools/list" {:result {:tools [mcp-description]}}
    "tools/call" (let [resp (apply fn (map #(get arguments %) arg-list))]
                   {:result {:content [{:type "text"
                                        :text (json/generate-string resp)}]}})
    nil))

(defmethod close-server :fn [_])

(defn- call-tool [dispatch servers fun args]
  (let [[server-name name] (dispatch fun)
        srv (servers server-name)]
    (call-server srv "tools/call" {:name name
                                   :arguments (json/parse-string args)})))

(defn- extract-tool-text [subj]
  (s/join " "
          (->> (get-in subj [:result :content])
               (filter #(= (:type %) "text"))
               (map :text))))

(defn- query-model- [host endpoint key body]
  (:body (http/post (str host endpoint)
                    {:headers {"Authorization" (str "Bearer " key)}
                     :content-type :json
                     :as :json
                     ;; :debug true
                     ;; :debug-body true
                     :form-params body})) )

(defn- split-lines [subj]
  (cond-> subj
    (:content subj) (update :content s/split-lines)
    (:reasoning subj) (update :reasoning s/split-lines)))

(defn- join-lines [subj]
  (cond-> subj
      (:content subj) (update :content #(s/join "\n" %))
      (:reasoning subj) (update :reasoning #(s/join "\n" %))))

(defmulti query-model (fn [x & _] x))

(defmethod query-model :default [_ host endpoint key model messages tools]
  (let [resp (query-model- host
                           endpoint
                           key
                           {:model model
                            :messages (map join-lines messages)
                            :tools tools})
        {choices :choices
         {input :prompt_tokens
          output :completion_tokens} :usage} resp]
    {:usage {:input input
             :output output}
     :resp [(split-lines (:message (first choices)))]}))

(defmethod query-model :openai-responses [_ host endpoint key model messages tools]
  (let [resp (query-model- host
                           endpoint
                           key
                           {:model model
                            :messages messages
                            :tools tools})
        {output :output
         {input :input_tokens
          output :output_tokens} :usage} resp]
    {:usage {:input input
             :output output}
     :resp output}))

(defmethod query-model :anthropic [_ host endpoint key model messages tools]
  (:body (http/post (str host endpoint)
                    {:headers {"Authorization" (str "Bearer " key)}
                     :content-type :json
                     :as :json
                     ;; :debug true
                     ;; :debug-body true
                     :form-params {:model model
                                   :max_tokens 4096
                                   :messages messages
                                   :tools tools}})))

(defn- call-tools [dispatch servers topic subj tools-callback]
  (for [{{:keys [name arguments]
          :as tc} :function
         id :id} subj]
    (do
      (when tools-callback
        (tools-callback tc))
      (let [r (call-tool dispatch servers name arguments)]
        {:role "tool"
         :tool_call_id id
         :content (extract-tool-text r)}))))

(defn- ensure-system-message [context topic]
  (let [messages (get-in context [:messages topic])
        {{config-message :message} :config} context]
    (if messages
      context
      (assoc-in context
                [:messages topic] [{:role "system"
                                    :content [(or config-message
                                                  *default-message*)]}]))))

(defn- render-tool-call [{:keys [name arguments]}]
  (str name "(" (->> (json/parse-string arguments)
                     (map (fn [[k v]]
                            (str k "=" (pr-str v))))
                     (s/join ", ")) ");"))

(defn interact
  "Perform model interaction cycle.
   With tools call if necessary etc."
  [context topic tools-callback]
  (let [{{host :host
          key :key
          endpoint :endpoint
          model :model
          dialect :dialect} :config
         tools :tools
         ms :messages} context
        messages (map #(select-keys % [:content :role :name :refusal
                                       :tool_calls :tool_call_id])
                      (get ms topic))
        key (if (map? key) (secrets/lookup key) key)]
    (let [{{in :input
            out :output} :usage
           resp :resp} (query-model dialect
                                    host
                                    (or endpoint *default-endpoint*)
                                    key
                                    model
                                    messages
                                    tools)
          context (-> context
                      (update-in [:messages topic] into resp)
                      (update :usage assoc
                              :input_tokens in :output_tokens out)
                      (update-in [:usage :input_tokens_total] (fnil + 0) in)
                      (update-in [:usage :output_tokens_total] (fnil + 0) out))]
      (if-let [tool_calls (some :tool_calls resp)]
        (let [tools_result (call-tools (:dispatch context)
                                       (:servers context)
                                       topic
                                       tool_calls
                                       tools-callback)
              context (update-in context
                                 [:messages topic]
                                 into
                                 (map split-lines tools_result))]
          (interact context topic tools-callback))
        context))))

(def ^:dynamic *default*)

(defn default []
  (or
   (when-let [v (ns-resolve *ns* '*ai-default*)]
     (var-get v))
   *default*))

(defn- delete-messages [context topic msg-nums]
  (swap! context
         update-in [:messages topic]
         (fn [ms]
           (->> ms
                (keep-indexed (fn [idx m] (if (msg-nums idx) nil m)))
                vec))))

(defn ensure-mcp-servers-started
  "Ensure that all MCP servers started.
   context - optional, atom keeping model interaction state
             when omitted, (default) is used."
  ([] (ensure-mcp-servers-started (default)))
  ([context]
   (doseq [{:keys [name] :as srv-cfg} (get-in @context [:config :servers])]
     (when-not (get-in @context [:servers name])
       (let [srv (init-server srv-cfg)]
         (call-server srv
                      "initialize"
                      {:protocolVersion "2024-05-01"
                       :capabilities {} 
                       :clientInfo {:name "Quasi una fantasia"
                                    :version "0.16"}})
         (call-server srv "notifications/initialized" {})
         (swap! context update :servers assoc name srv)
         (let [tool-list (get-in (call-server srv "tools/list" {})
                                 [:result :tools])
               tools (for [tool tool-list]
                       {:type "function"
                        :function {:name (str name "__" (:name tool))
                                   :description (:description tool)
                                   :parameters (:inputSchema tool)}})
               dispatch (into {} (for [{tool-name :name} tool-list]
                                   [(str name "__" tool-name) [name tool-name]]))]
           (swap! context update :tools concat tools)
           (swap! context update :dispatch merge dispatch)))))))

(defn- perform-query [context topic query callback]
  (swap! context dissoc :exception)
  (swap! context assoc :log ["Ensure MCP servers started"])
  (when callback (callback))
  (ensure-mcp-servers-started context)
  (let [entry (str "Querying " (get-in @context [:config :model]))
        tools-callback (fn [subj]
                         (let [entry (render-tool-call subj)]
                           (swap! context update :log conj entry)
                           (when callback (callback))))]
    (swap! context update :log conj entry)
    (when callback (callback))
    (try
      (reset! context (-> @context
                          (ensure-system-message topic)
                          (update-in [:messages topic]
                                     conj {:role "user"
                                           :content (s/split-lines query)})
                          (interact topic tools-callback)))
      (catch Exception ex
        (swap! context assoc :exception ex))
      (finally (swap! context dissoc :log)))))

(defn- topic-num [subj]
  (let [n (name subj)]
    (or (when (s/starts-with? n "p")
          (parse-long (subs n 1)))
        0)))

(defn- current-topic-num [{msgs :messages}]
  (->> msgs
       keys
       (map topic-num)
       (remove nil?)
       (into [0])
       (apply max)))

(defn- current-topic [ctx]
  (keyword (str "p" (current-topic-num ctx))))

(defn- next-topic [ctx]
  (keyword (str "p" (inc (current-topic-num ctx)))))

(defn clone
  ([] (clone (default)))
  ([context] (atom (select-keys @context [:config]))))

(defn- view-with-reason [content reasoning]
  (if reasoning
    (v/pack [content
             (v/details "Reasoning"
                        (v/hint reasoning :markdown))])
    content))

(defn status
  ([] (status @(default) (current-topic @(default))))
  ([context] (status context (current-topic context)))
  ([context topic]
   (if-let [ex (:exception context)]
     (v/highlight (ex-message ex) "error")
     (if-let [log (:log context)]
       (v/text (take-last 16 log))
       (let [{:keys [content
                     reasoning]} (-> context
                                     (get-in [:messages topic])
                                     last)]
         (view-with-reason (v/hint content :markdown)
                           reasoning))))))

(defn p
  "Prompt the model. Args are:
   query - the prompt
   context - optional, atom keeping model interaction state
             when omitted, (default) is used.
   topic - optional, a keyword representing a discussion topic
           topic holds separate context"
  ([query] (p (default) (current-topic @(default)) query))
  ([arg query] (if (keyword? arg)
                 (p (default) arg query)
                 (p arg (current-topic @arg) query)))
  ([context topic query]
   (perform-query context topic query
                  #(v/report-progress (v/text (:log @context))))
   (status @context topic)))

(defn p*
  "Prompt the model with a clean context. Args are:
   query - the prompt
   context - optional, atom keeping model interaction state
             when omitted, (default) is used.
   topic - optional, a keyword representing a discussion topic
           topic holds separate context"
  ([query] (p (default) (next-topic @(default)) query))
  ([arg query] (if (keyword? arg)
                 (p (default) arg query)
                 (p arg (next-topic @arg) query)))
  ([context topic query] (p context topic query)))

(defn start
  "Initiate model interactions. Args are:
   query - the prompt
   context - optional, atom keeping model interaction state
             when omitted, (default) is used.
   topic - optional, a keyword representing a discussion topic
           topic holds separate context"
  ([query] (start (default) (current-topic @(default)) query))
  ([arg query] (if (keyword? arg)
                 (start (default) arg query)
                 (start arg (current-topic @arg) query)))
  ([context topic query]
   (v/involve context
              #(perform-query % topic query nil)
              status)))

(defn stop-mcp-servers
  "Stop all MCP servers.
   context - optional, atom keeping model interaction state
             when omitted, (default) is used."
  ([] (stop-mcp-servers (default)))
  ([context]
   (doseq [[name srv] (:servers @context)]
     (close-server srv)
     (swap! context update :servers dissoc name))
   (swap! context dissoc :tools)
   (swap! context dissoc :dispatch)
   nil))

(defn tools
  "List tools available in started MCP servers.
   context - optional, atom keeping model interaction state
             when omitted, (default) is used."
  ([] (tools (default)))
  ([context]
   (v/table
    [:name :params :description]
    (for [{{fun :name
            {params :properties} :parameters
            desc :description} :function} (:tools @context)]
      {:name fun
       :params (->> params
                    keys
                    (map name)
                    (s/join ", "))
       :description desc}))))

(defn servers
  "List configured MCP servers.
   context - optional, atom keeping model interaction state
             when omitted, (default) is used."
  ([] (servers (default)))
  ([context]
   (v/table
    [:name :started :cmd]
    (for [srv (get-in @context [:config :servers])]
      (assoc srv :started (when (get-in @context [:servers (:name srv)])
                            "yes"))))))

(defn- render-tool-calls [subj]
  (->> subj
       (map :function)
       (map render-tool-call)))

(defn- render-log-entry [subj]
  (let [{:keys [content tool_calls role reasoning] :as all} subj
        content (if tool_calls
                  (render-tool-calls tool_calls)
                  content)
        summary (if (> (count content) 1)
                  (first content)
                  (if reasoning
                    (first content)))
        color (cond tool_calls      "symbol"
                    (= role "user") "keyword"
                    (= role "tool") "class")
        build (cond tool_calls      #(v/code % "js")
                    (= role "tool") v/text
                    :else           #(v/hint % :markdown))]
    (assoc all :content
           (if summary
             (v/details (v/highlight summary color)
                        (view-with-reason (build content)
                                          reasoning))
             (v/highlight (first content) color)))))

(defn log
  "Show conversation logs. The log also contains MCP server interactions.
   Args are:
   query - the prompt
   context - optional, atom keeping model interaction state
             when omitted, (default) is used.
   topic - optional, a keyword representing a discussion topic
           topic holds separate context"
  ([] (log (default)))
  ([arg] (if (keyword? arg)
           (log (default) arg)
           (v/text-table
            [:idx :topic :role :content]
            (with-meta
              (map render-log-entry
                   (apply concat (for [[topic recs] (:messages @arg)]
                                   (map-indexed #(assoc %2 :topic topic :idx %1)
                                                recs))))
              ;; Just a hack - tables dont expect complex cell content
              {:shashurup.quf/range {:more? false}}))))
  ([context topic]
   (v/text-table
    [:idx :role :content]
    (map render-log-entry
         (map-indexed #(assoc %2 :idx %1)
                      (get-in @context [:messages topic]))))))
