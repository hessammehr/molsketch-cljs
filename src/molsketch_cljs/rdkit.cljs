(ns molsketch-cljs.rdkit
  "Load the shared RDKit runtime on demand in the browser and Node.")

(goog-define BROWSER_ONLY false)

(defonce ^:private pending (atom nil))
(defonce ^:private runtime (atom nil))
(defonce ^:private browser-loader (atom nil))

(defn configure-browser! [load-toolkit]
  (reset! browser-loader load-toolkit))

(defn loaded [] @runtime)

(defn ready! []
  (or @pending
      (let [promise
            (try
              (if (or BROWSER_ONLY (exists? js/window))
                (cond
                  @browser-loader (@browser-loader)
                  (exists? js/initRDKitModule)
                  (js/initRDKitModule
                   #js {:locateFile (fn [filename]
                                      (str (js/URL. (str "vendor/" filename) (.-baseURI js/document))))})
                  :else (js/Promise.reject (js/Error. "The chemistry toolkit has not loaded. Refresh the page and try again.")))
                ((js/require "@rdkit/rdkit")))
              (catch :default error (js/Promise.reject error)))]
        (reset! pending (.then promise (fn [^js toolkit]
                                        ;; Recognize dependent ring configurations retained in native files.
                                        (.use_legacy_stereo_perception toolkit false)
                                        (reset! runtime toolkit))
                               (fn [error] (reset! pending nil) (throw error)))))))

(defn use-molecule [^js toolkit input f]
  (let [^js molecule (.get_mol toolkit input "{\"removeHs\":false}")]
    (when-not molecule (throw (ex-info "The chemical structure could not be parsed" {:kind :rdkit-parse})))
    (try (f molecule) (finally (.delete molecule)))))

(defn parse-error-log [^js toolkit input]
  (when-let [^js log (when (.-set_log_capture toolkit) (.set_log_capture toolkit "rdApp.error"))]
    ;; The capture is scoped to one synchronous call, including its cleanup.
    (try
      (if-let [^js molecule (.get_mol toolkit input "{\"removeHs\":false}")]
        (do (.delete molecule) nil)
        (.get_buffer log))
      (finally (.delete log)))))

(defn with-molecule [input f]
  (.then (ready!) #(use-molecule % input f)))
