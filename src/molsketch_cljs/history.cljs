(ns molsketch-cljs.history)

(defn create [document]
  {:past [] :present document :future []})

(defn commit [history document & [force?]]
  (if (and (not force?) (= (:present history) document))
    history
    {:past (conj (:past history) (:present history))
     :present document :future []}))

(defn undo [{:keys [past present future] :as history}]
  (if (seq past)
    {:past (pop past) :present (peek past) :future (conj future present)}
    history))

(defn redo [{:keys [past present future] :as history}]
  (if (seq future)
    {:past (conj past present) :present (peek future) :future (pop future)}
    history))
