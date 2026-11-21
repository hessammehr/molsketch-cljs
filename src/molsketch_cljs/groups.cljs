(ns molsketch-cljs.groups
  (:require [clojure.set :as set]))

(defn parent-index [groups]
  (into {} (for [[id members] groups member members] [member [:groups id]])))

(defn root [parents item]
  (loop [item item]
    (if-let [parent (parents item)] (recur parent) item)))

(defn parent-chain [parents item]
  (take-while some? (iterate parents (parents item))))

(defn common-parent [parents items]
  (let [[path & other-paths] (map #(parent-chain parents %) items)
        higher (map set other-paths)]
    (some (fn [group] (when (every? #(contains? % group) higher) group)) path)))

(defn roots [groups items]
  (let [parent (parent-index groups)]
    (set (map #(root parent %) items))))

(defn leaves [groups [kind id :as item]]
  (if (= kind :groups)
    (mapcat #(leaves groups %) (get groups id)) [item]))

(defn expand [groups items]
  (if (seq groups) (into #{} (mapcat #(leaves groups %) (roots groups items))) items))

(defn retain [groups items]
  (loop [groups groups]
    (let [present (into items (map #(vector :groups %) (keys groups)))
          kept (into {} (keep (fn [[id members]]
                                 (when-let [members (not-empty (set/intersection present members))]
                                   [id members]))) groups)]
      (if (= kept groups) kept (recur kept)))))

(defn valid? [groups items]
  (let [parent (parent-index groups)
        group-items (set (map #(vector :groups %) (keys groups)))]
    (and (every? #(and (js/Number.isSafeInteger %) (pos? %)) (keys groups))
         (not-any? (set (keys groups)) (map second items))
         (= (count parent) (reduce + (map count (vals groups))))
         (every? #(and (set? %) (seq %) (set/subset? % (set/union group-items items))) (vals groups))
         (every? (fn [item]
                   (loop [seen #{} item item]
                     (cond (nil? item) true (seen item) false
                           :else (recur (conj seen item) (parent item))))) group-items))))
