(ns molsketch-cljs.agent-cli
  (:require ["fs" :as fs]
            ["path" :as path]
            [clojure.string :as str]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.rxn :as rxn]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.drawio :as drawio]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.chemistry :as chemistry]))

(def usage "molsketch agent — --input FILE | --new, [--link-steps], [--plan JSON_FILE | -], [--inspect JSON_FILE], [--properties], [--chemdraw-stereobonds], [--chemdraw-circles], [--write FILE]…\nOutputs: .molsketch .svg .emf .drawio .cdx .cdxml .mol .sdf .rxn .smi. Without --inspect, prints the drawing snapshot. --properties includes the formula, masses in Da and charge.")

(defn options [args]
  (loop [args args result {:write []}]
    (if-let [flag (first args)]
      (cond
        (= flag "--new") (recur (rest args) (assoc result :new true))
        (= flag "--link-steps") (recur (rest args) (assoc result :link-steps? true))
        (= flag "--properties") (recur (rest args) (assoc result :properties? true))
        (= flag "--chemdraw-stereobonds") (recur (rest args) (assoc result :chemdraw-stereobonds? true))
        (= flag "--chemdraw-circles") (recur (rest args) (assoc result :chemdraw-circles? true))
        (= flag "--help") (assoc result :help true)
        (#{"--input" "--plan" "--inspect" "--write"} flag)
        (do (agent/require! (and (second args) (not (str/starts-with? (second args) "--"))) (str "Missing value for " flag))
            (recur (drop 2 args) (if (= flag "--write") (update result :write conj (second args))
                                   (assoc result (keyword (subs flag 2)) (second args)))))
        :else (throw (ex-info (str "Unknown option " flag) {}))) result)))

(defn read-input [filename link-steps?]
  (let [extension (str/lower-case (path/extname filename))]
    (cond
      (= extension ".cdx") (transfer/read-binary (fs/readFileSync filename))
      (= extension ".pdf") (transfer/read-pdf (fs/readFileSync filename))
      (raster-artwork/filename? filename) (transfer/read-raster (fs/readFileSync filename))
      :else (transfer/read-text (fs/readFileSync filename "utf8") filename nil {:link-steps? link-steps?}))))

(defn encode [document filename & [circles?]]
  (case (str/lower-case (path/extname filename))
    (".molsketch" ".edn") (native/write document)
    ".svg" (svg/write document)
    ".cdx" (js/Buffer.from (chemdraw/write-binary document circles?))
    ".cdxml" (cdxml/write-for-transfer document circles?)
    (".smi" ".smiles") (-> (reaction-smiles/write document) (.then #(str % "\n")))
    (throw (ex-info (str "Unsupported output extension: " filename) {}))))

(defn export-warnings [document filename & [circles?]]
  (let [extension (str/lower-case (path/extname filename))]
    (cond-> (vec (concat (when (#{".cdx" ".cdxml" ".molsketch" ".edn" ".svg" ".emf" ".drawio"} extension)
                            (analysis/warnings document))
                         (case extension ".cdx" (chemdraw/export-warnings document circles?) ".cdxml" (cdxml/export-warnings document circles?)
                      (".svg" ".emf" ".drawio") (drawing/artwork-warnings document)
                      (".mol" ".sdf" ".rxn") (concat (chemdraw/radical-warnings document)
                                                    (drawing/embedded-artwork-omission document))
                      (".smi" ".smiles") (concat (reaction-smiles/warnings document)
                                                 (drawing/embedded-artwork-omission document)) [])))
      (and (#{".mol" ".sdf"} extension) (some #(not= :bracket (:kind %)) (vals (:objects document))))
      (conj "This chemical format omits captions and arrows; retain the drawing or SVG as well."))))

(defn encode-file [document filename & [circles?]]
  (let [extension (str/lower-case (path/extname filename))
        warnings (export-warnings document filename circles?)]
    (cond
      (#{".svg" ".drawio"} extension)
      (-> (if (= ".svg" extension) (svg/export-drawing document) (drawio/export-drawing document))
          (.then (fn [{:keys [source] losses :warnings}]
                   {:path filename :content source :warnings (into warnings losses)})))
      (= ".emf" extension)
      (-> (emf/export-drawing document)
          (.then (fn [{:keys [bytes] losses :warnings}]
                   {:path filename :content bytes :warnings (into warnings losses)})))
      (#{".mol" ".sdf" ".rxn"} extension)
      (-> (if (= ".rxn" extension) (rxn/write document)
              (chemistry/export-ctfile document (if (= ".mol" extension) :mol :sdf)))
          (.then (fn [{:keys [text] :as result}]
                   {:path filename :content text :warnings (into warnings (:warnings result))})))
      :else (-> (js/Promise.resolve (encode document filename circles?))
          (.then (fn [content] {:path filename :content content :warnings warnings}))))))

(defn run [{:keys [input new plan inspect write link-steps? chemdraw-stereobonds? chemdraw-circles? properties?]}]
  (agent/require! (not= (boolean input) (boolean new)) "Choose --input FILE or --new")
  (let [outputs (cond-> write inspect (conj inspect))
        resolved (mapv #(path/resolve %) outputs)
        protected (set (map #(path/resolve %) (remove #(or (nil? %) (= "-" %)) [input plan])))]
    (agent/require! (= (count resolved) (count (set resolved))) "Output paths must be distinct")
    (agent/require! (not-any? protected resolved) "An output must not overwrite its input or command plan")
    (-> (if input (read-input input link-steps?) (js/Promise.resolve m/blank))
        (.then analysis/await-pending)
        (.then (fn [document]
                 (if (or (seq (cip/marked-items document))
                         (and plan (seq (analysis/marked-ids document))))
                   (.then (chemistry/ready!) (constantly document))
                   document)))
        (.then (fn [document]
                 (if plan (agent/apply-plan document #{} (agent/parse (fs/readFileSync (if (= plan "-") 0 plan) "utf8")))
                   {:document document :selection #{} :ids {}})))
        (.then (fn [{:keys [document selection] :as result}]
                 (if properties?
                   (.then (chemistry/molecular-properties document selection)
                          #(assoc result :molecular-properties %))
                   result)))
        (.then (fn [{:keys [document selection ids molecular-properties notices]}]
                 ;; Encode every requested format before writing anything. An
                 ;; unsupported chemical conversion leaves no partial outputs.
                 (let [native-copy (delay (chemistry/prepare-chemdraw-stereo document))
                        encode-output (fn [filename]
                                        (if (and chemdraw-stereobonds?
                                                 (#{".cdx" ".cdxml"} (str/lower-case (path/extname filename))))
                                          (.then @native-copy #(encode-file % filename chemdraw-circles?))
                                          (encode-file document filename chemdraw-circles?)))]
                   (-> (js/Promise.all (into-array (map encode-output write)))
                       (.then (fn [contents]
                                (let [files (array-seq contents)
                                      notices (if-let [message (m/import-notice document)] (into [message] notices) notices)
                                      snapshot (cond-> (assoc (agent/inspect document selection) :ids ids
                                                              :exports (mapv #(dissoc % :content) files))
                                                 molecular-properties (assoc :molecular-properties molecular-properties)
                                                 (seq notices) (assoc :notices notices))]
                                  (doseq [{:keys [path content]} files]
                                    (fs/writeFileSync path content))
                                  (if inspect (fs/writeFileSync inspect (str (agent/json snapshot) "\n"))
                                    (.write (.-stdout js/process) (str (agent/json snapshot) "\n")))))))))))))

(defn main [& args]
  (-> (js/Promise.resolve nil)
      (.then (fn [_] (let [opts (options args)] (if (:help opts) (println usage) (run opts)))))
      (.catch (fn [error] (.write (.-stderr js/process) (str (.-message error) "\n")) (set! (.-exitCode js/process) 1)))))
