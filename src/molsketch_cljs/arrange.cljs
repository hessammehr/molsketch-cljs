(ns molsketch-cljs.arrange
  "Rigid fragment layout and drawing transforms, shared by manual and agent edits."
  (:require [clojure.set :as set]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.util :as v]))

(defn bounds [document selection] (drawing/bounds (m/selected-document document selection)))
(defn center [[l t r b]] [(/ (+ l r) 2) (/ (+ t b) 2)])

(defn units [document selection]
  (when (seq selection)
    (let [selected (m/selected-document document selection)
          groups (:groups selected)
          roots (sort (filter #(= :groups (first %)) (groups/roots groups (m/all-items selected))))
          grouped (map #(set (groups/leaves groups %)) roots)
          members (into #{} cat grouped)
          molecules (for [ids (m/components selected)
                          :let [atoms (into #{} (comp (map #(vector :nodes %)) (remove members)) ids)]
                          :when (seq atoms)] atoms)
          standalone (remove members (map #(vector :objects %) (sort (keys (:objects selected)))))]
      (concat grouped molecules (map hash-set standalone)))))

(defn duplicate [document selection offset]
  (when-not (seq selection) (throw (ex-info "Select something to duplicate" {})))
  (m/append-document document (m/selected-document document selection) offset))

(defn rotate [document selection angle origin]
  (let [origin (or origin (center (bounds document selection)))]
    (m/transform-selection document selection #(v/transform-with-origin (fn [p] (v/rotate-degrees p angle)) % origin))))

(defn scale [document selection factor origin]
  (let [origin (or origin (center (bounds document selection)))]
    (m/transform-selection document selection #(v/transform-with-origin (fn [p] (v/scale p factor)) % origin))))

(defn reflect [document selection axis]
  (when-not (seq selection) (throw (ex-info "Select something to reflect" {})))
  (when-not (#{:x :y} axis) (throw (ex-info "Reflection axis must be x or y" {})))
  (let [ids (m/selection-nodes document selection)
        _ (when-not (every? #(set/subset? (m/neighbours document %) ids) ids)
            (throw (ex-info "Select complete structures before reflecting to preserve stereochemistry" {})))
        origin (center (bounds document selection))
        f #(v/transform-with-origin (fn [[x y]] (if (= axis :x) [(- x) y] [x (- y)])) % origin)
        result (m/transform-selection document selection f)
        alignment (if (= axis :x) {:left :right :right :left} {:above :below :below :above})
        result (reduce (fn [doc id]
                         (update-in doc [:nodes id]
                                    (fn [node]
                                      (cond-> node
                                        (:label-alignment node) (update :label-alignment #(get alignment % %))
                                        (and (= axis :x) (:label-anchor node)) (update :label-anchor #(get {:start :end :end :start} % %))
                                        (and (= axis :x) (contains? node :label-reverse?)) (update :label-reverse? not))))) result ids)
        result (update result :bonds
                       #(into {} (for [[id bond] %]
                                   [id (if-let [display (and (set/subset? (set (:nodes bond)) ids)
                                                            (get {:wedge :hash :hash :wedge :wedge-end :hash-end :hash-end :wedge-end} (:display bond)))]
                                         (assoc bond :display display) bond)])))]
    ;; Keep captions readable and reflect their centres rather than their left
    ;; text anchors. Atom labels are laid out around the reflected atom centres.
    (reduce (fn [doc [kind id]]
              (let [object (get-in document [kind id])]
                (if (and (= kind :objects) (= :text (:kind object)))
                  (let [c (center (drawing/bounds (assoc document :nodes {} :bonds {} :objects {id object})))
                        delta (v/displacement c (f c))]
                    (assoc-in doc [:objects id] (m/transform-object object #(v/translate % delta)))) doc))) result selection)))

(defn align [document selection mode]
  (let [parts (vec (units document selection))
        _ (when (< (count parts) 2) (throw (ex-info "Select at least two fragments or drawing objects to align" {})))
        boxes (mapv #(bounds document %) parts)
        axis (if (#{:left :center :right} mode) 0 1)
        lo (reduce min (map #(nth % axis) boxes)) hi (reduce max (map #(nth % (+ 2 axis)) boxes))
        target (case mode (:left :top) lo (:right :bottom) hi (:center :middle) (/ (+ lo hi) 2))
        anchor (fn [box] (case mode (:left :top) (nth box axis) (:right :bottom) (nth box (+ 2 axis))
                                   (:center :middle) (/ (+ (nth box axis) (nth box (+ 2 axis))) 2)))]
    (reduce (fn [doc [part box]]
              (let [delta (- target (anchor box)) offset (if (zero? axis) [delta 0] [0 delta])]
                (m/transform-selection doc part #(v/translate % offset)))) document (map vector parts boxes))))

(defn distribute [document selection axis]
  (let [index (if (= axis :x) 0 1)
        parts (sort-by #(nth (bounds document %) index) (units document selection))
        _ (when (< (count parts) 3) (throw (ex-info "Select at least three fragments or drawing objects to distribute" {})))
        boxes (mapv #(bounds document %) parts)
        size #(- (nth % (+ index 2)) (nth % index))
        start (nth (first boxes) index) end (nth (last boxes) (+ index 2))
        gap (/ (- end start (reduce + (map size boxes))) (dec (count boxes)))]
    (:document
     (reduce (fn [{:keys [document cursor]} [part box]]
               (let [delta (- cursor (nth box index)) offset (if (zero? index) [delta 0] [0 delta])]
                 {:document (m/transform-selection document part #(v/translate % offset)) :cursor (+ cursor (size box) gap)}))
             {:document document :cursor start} (map vector parts boxes)))))
