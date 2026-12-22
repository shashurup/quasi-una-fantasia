(ns shashurup.quf.wine-crate
  (:require [goog.dom :as gdom]
            [goog.style :as gstyle]
            [clojure.string :as string]))

;; This is https://github.com/ibdknox/crate
;; stripped down to the essence

(def ^:dynamic current-ns "http://www.w3.org/1999/xhtml")

(def ^:dynamic ns-prefix-map {})

(def xmlns {:xhtml "http://www.w3.org/1999/xhtml"
            :svg "http://www.w3.org/2000/svg"})

(defprotocol Element
  (-elem [this]))

(declare elem-factory)

(defn- as-content [parent content]
  (doseq [c content]
    (let [child (cond
                  (satisfies? Element c) (-elem c)
                  (nil? c) nil
                  (map? c) (throw "Maps cannot be used as content")
                  (string? c) (gdom/createTextNode c)
                  (vector? c) (elem-factory c)
                  ;;TODO: there's a bug in clojurescript that prevents seqs from
                  ;; being considered collections
                  (seq? c) (as-content parent c)
                  (.-nodeName c) c
                  (.-get c) (.get c 0)
                  :else (gdom/createTextNode (str c)))]
      (when child
        (gdom/appendChild parent child)))))

(defn- dom-style
  ([elem v]
   (cond
     (string? v) (. elem (setAttribute "style" v))
     (map? v) (doseq [[k v] v]
                (dom-style elem k v)))
   elem)
  ([elem k v] (gstyle/setStyle elem (name k) v)))

(defn- dom-attr
  ([elem attrs]
   (when elem
     (if-not (map? attrs)
       (. elem (getAttribute (name attrs)))
       (do
         (doseq [[k v] attrs]
           (dom-attr elem k v))
         elem))))
  ([elem k v]
   (if (= k :style)
     (dom-style elem v)
     (. elem (setAttribute (name k) v)))
   elem))

;; From Weavejester's Hiccup: https://github.com/weavejester/hiccup/blob/master/src/hiccup/core.clj#L57
(def ^{:doc "Regular expression that parses a CSS-style id and class from a tag name." :private true}
  re-tag #"([^\s\.#]+)(?:#([^\s\.#]+))?(?:\.([^\s#]+))?")

(defn- normalize-map-attrs [map-attrs]
  (into {} (map (fn [[n v]] (if (true? v) [n (name n)] [n v]))
                (filter (comp boolean second)
                        map-attrs))))

(defn- normalize-element
  "Ensure a tag vector is of the form [prefix tag-name attrs content]."
  [[tag & content]]
  (when (not (or (keyword? tag) (symbol? tag) (string? tag)))
    (throw (str tag " is not a valid tag name.")))
  (let [[_ tag id class] (re-matches re-tag (name tag))
        [prefix tag]     (let [parts (string/split tag #":")]
                           (if (= 1 (count parts))
                             [nil (first parts)]
                             parts))
        tag-attrs        (into {}
                               (filter #(not (nil? (second %)))
                                       {:id (or id nil)
                                        :class (if class (string/replace class #"\." " "))}))
        map-attrs        (first content)]
    (if (map? map-attrs)
      [prefix tag (merge tag-attrs (normalize-map-attrs map-attrs)) (next content)]
      [prefix tag tag-attrs content])))

(defn- extract-ns-prefixes [attrs]
  (->> attrs
       (map (fn [[k v]]
              [(string/split (name k) #":") v]))
       (filter #(= (count (first %)) 2))
       (filter #(= (ffirst %) "xmlns"))
       (map (fn [[[_ k] v]] [k v]))
       (into {})))

(def create-elem (if (.-createElementNS js/document)
                   (fn [nsp tag]
                     (.createElementNS js/document nsp tag))
                   (fn [_ tag]
                     (.createElement js/document tag))))

(defn- elem-factory [tag-def]
  (let [[prefix tag attrs content] (normalize-element tag-def)]
    (binding [ns-prefix-map (merge ns-prefix-map (extract-ns-prefixes attrs))
              current-ns (attrs :xmlns current-ns)]
      (let [elem (create-elem (ns-prefix-map prefix current-ns) tag)]
        (dom-attr elem attrs)
        (as-content elem content)
        elem))))

(defn html [& tags]
  (let [res (map elem-factory tags)]
    (if (second res)
      res
      (first res))))
