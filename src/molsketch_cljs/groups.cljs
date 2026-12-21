(ns molsketch-cljs.groups
  (:require [clojure.set :as set]))

;; Moving artwork changes its coordinates but retains the same group memberships.
(defonce ^:private parent-indices (js/WeakMap.))

(defn parent-index [groups]
  (if (empty? groups) {}
    (or (.get parent-indices groups)
        (let [parents (into {} (for [[id members] groups member members] [member [:groups id]]))]
          (.set parent-indices groups parents)
          parents))))

(defn root [parents item]
  (loop [item item]
    (if-let [parent (parents item)] (recur parent) item)))

(defn parent-chain [parents item]
  (take-while some? (iterate parents (parents item))))

(defn common-parent [parents items]
  (let [[path & other-paths] (map #(parent-chain parents %) items)
        higher (map set other-paths)]
    (some (fn [group] (when (every? #(contains? % group) higher) group)) path)))

(defn- with-members [items members]
  (if (seq members) (vary-meta items assoc ::members members) items))

(defn select-member [item]
  (with-members #{item} #{item}))

(defn member-selection [groups items]
  (if (seq groups)
    (with-members items (into #{} (filter (parent-index groups)) items))
    items))

(defn item-selection [groups item]
  (member-selection groups #{item}))

(defn selected-members [items]
  (set/intersection (::members (meta items)) items))

(defn roots [groups items]
  (let [parent (parent-index groups)
        select-root (partial root parent)
        members (into #{} (filter parent) (selected-members items))
        outer (into #{} (comp (remove members) (map select-root)) items)
        ;; An ordinary pick of the same outer group supersedes its exact member picks.
        members (into #{} (remove (comp outer select-root)) members)]
    (with-members (into outer members) members)))

(defn toggle-member
  "Toggle one item, removing its whole group if that group is already selected."
  [groups items item]
  (let [items (roots groups items)
        selected (or (items item) (items (root (parent-index groups) item)))]
    (if selected
      (disj items selected)
      (into (member-selection groups (into #{item} (selected-members items))) items))))

(defn leaves [groups [kind id :as item]]
  (if (= kind :groups)
    (mapcat #(leaves groups %) (get groups id)) [item]))

(defn expand [groups items]
  (if (seq groups)
    (let [outer (roots groups items)]
      (into (with-meta #{} (meta outer)) (mapcat #(leaves groups %)) outer))
    items))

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
