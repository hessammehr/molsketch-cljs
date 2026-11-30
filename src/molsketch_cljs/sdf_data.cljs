(ns molsketch-cljs.sdf-data
  "Edit record metadata independently of the drawing and the exported connection tables."
  (:require [clojure.string :as str]
            [molsketch-cljs.model :as m]))

(defn- record-index [records nodes]
  (first (keep-indexed #(when (some nodes (:nodes %2)) %1) records)))

(defn record-source [document atom]
  (when (get-in document [:nodes atom])
    (let [records (vec (m/drawing-records document))
          component (m/component document atom)
          index (or (record-index records #{atom}) (record-index records component))
          record (get records index {:nodes component :name (:name document)})]
      {:index index :record record})))

(defn selected-record-atom [document atoms]
  (when-let [atom (first atoms)]
    (let [records (vec (m/drawing-records document))
          scopes (into #{} (mapcat (fn [component]
                                     (when-let [picked (seq (filter atoms component))]
                                       (let [fallback (or (record-index records component) component)]
                                         (map #(or (record-index records #{%}) fallback) picked)))))
                       (m/components document))]
      (when (= 1 (count scopes)) atom))))

(defn- data-error [message field]
  (throw (ex-info message {:field field})))

(defn field-name [line]
  (second (re-matches #">[^<]*<([^>]+)>.*" line)))

(defn- read-fields [existing fields]
  (reduce (fn [properties row]
            (when-not (and (vector? row) (= 2 (count row)) (every? string? row))
              (data-error "Each data field needs a name and a text value." :fields))
            (let [[key raw] row
                  value (str/replace raw #"\r\n?" "\n")]
              (when (contains? properties key)
                (data-error (str "Field names must be unique. " key " appears twice.") :fields))
              (when (not= value (get existing key))
                (when (or (str/blank? key) (re-find #"[<>\u0000-\u001f]" key))
                  (data-error "Enter a field name without angle brackets or line breaks." :fields))
                (when (and (seq value)
                           (some #(or (str/blank? %) (str/starts-with? % "$$$$")
                                      (field-name %) (str/includes? % "\u0000"))
                                 (str/split value #"\n" -1)))
                  (data-error (str "Remove blank lines or SDF delimiters from " key ".") :fields)))
              (assoc properties key value)))
          {} fields))

(defn set-record [document atom title fields]
  (when-not (and (string? title) (not (re-find #"[\r\n\u0000]" title))
                 (not (str/starts-with? title "$$$$")))
    (data-error "Enter a title on a single line without an SDF delimiter." :title))
  (when-not (vector? fields) (data-error "Supply a list of data fields." :fields))
  (let [{:keys [index record]} (or (record-source document atom)
                                   (data-error "Choose an atom in the drawing." :atom))
        title (if (and (nil? (:name record)) (= "" title)) nil title)
        properties (read-fields (:properties record) fields)]
    (if (= [title properties] [(:name record) (or (:properties record) {})])
      document
      (let [updated (assoc record :name title :properties properties)
            records (vec (m/drawing-records document))]
        (assoc document :records (if (some? index) (assoc records index updated) (conj records updated)))))))

(defn data-present? [document]
  (some (fn [{:keys [name properties]}]
          (and (map? properties) (or (seq name) (seq properties))))
        (m/drawing-records document)))
