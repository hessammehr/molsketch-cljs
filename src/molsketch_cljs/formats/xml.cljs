(ns molsketch-cljs.formats.xml
  (:require [clojure.string :as str]
            ["@xmldom/xmldom" :refer [DOMParser]]))

(defn parse [text]
  (when (re-find #"(?i)<!ENTITY\b" text)
    (throw (ex-info "XML entity declarations are not supported" {})))
  (let [errors (atom [])
        parser (DOMParser. #js {:onError (fn [level message _]
                                          (swap! errors conj (str level ": " message)))})
        document (.parseFromString parser text "application/xml")]
    (when (or (seq @errors) (nil? (.-documentElement document)))
      (throw (ex-info "The XML file is not well formed" {:errors @errors})))
    document))

(defn escape-text [value]
  (str/escape (str value) {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;" \' "&apos;"}))

(defn attributes [attrs]
  (apply str (for [[k value] (sort-by (comp name key) attrs) :when (some? value)]
               (let [value (if (and (= k :style) (map? value))
                             (str/join ";" (for [[property setting] (sort-by (comp name key) value)]
                                             (str (name property) ":" setting))) value)]
                 (str " " (case k :xml-space "xml:space" :xlink-href "xlink:href" (name k))
                      "=\"" (str/escape (escape-text value) {\tab "&#9;" \newline "&#10;" \return "&#13;"}) "\"")))))

(defn hiccup [node]
  (cond
    (nil? node) ""
    (string? node) (escape-text node)
    (number? node) (str node)
    (and (vector? node) (keyword? (first node)))
    (let [[tag & tail] node
          [attrs children] (if (map? (first tail)) [(first tail) (rest tail)] [{} tail])]
      (str "<" (name tag) (attributes attrs) ">" (apply str (map hiccup children)) "</" (name tag) ">"))
    (sequential? node) (apply str (map hiccup node))
    :else (throw (ex-info "Invalid SVG node" {:node node}))))

(defn element-tree [node]
  (case (.-nodeType node)
    1 {:name (.-nodeName node)
       :attrs (into {} (for [i (range (.-length (.-attributes node))) :let [a (.item (.-attributes node) i)]]
                         [(.-name a) (.-value a)]))
       :children (vec (keep #(element-tree (.item (.-childNodes node) %)) (range (.-length (.-childNodes node)))))}
    3 (.-nodeValue node)
    4 {:cdata (.-nodeValue node)}
    7 {:processing-instruction [(.-target node) (.-data node)]}
    8 {:comment (.-nodeValue node)}
    nil))

(defn write-tree [node]
  (cond
    (string? node) (escape-text node)
    (:name node) (str "<" (:name node) (attributes (:attrs node)) ">"
                      (apply str (map write-tree (:children node))) "</" (:name node) ">")
    (:cdata node) (str "<![CDATA[" (str/replace (:cdata node) "]]>" "]]]]><![CDATA[>") "]]>")
    (:comment node) (str "<!--" (:comment node) "-->")
    (:processing-instruction node) (let [[target data] (:processing-instruction node)] (str "<?" target " " data "?>"))
    :else ""))

(defn surrounding-nodes [document]
  (let [nodes (map #(.item (.-childNodes document) %) (range (.-length (.-childNodes document))))
        [before after] (split-with #(not= 1 (.-nodeType %)) nodes)
        retain #(keep (fn [node] (when-not (and (= 7 (.-nodeType node)) (= "xml" (.-nodeName node)))
                                  (element-tree node))) %)]
    {:before (vec (retain before)) :after (vec (retain (rest after)))}))
