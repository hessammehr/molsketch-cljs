(ns molsketch-cljs.formats.cdx-reactions
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-anchors :as anchors]
            [molsketch-cljs.formats.cdx-arrow-curves :as arrow-curves]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-reaction-routes :as routes]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(def role-tags
  {:reactants 0xc01 :products 0xc02 :pluses 0xc03 :arrows 0xc04
   :above 0xc05 :below 0xc06 :atom-map 0xc00 :manual-map 0xc07 :auto-map 0xc08})

(def separator-tag-prefix "/molsketch/reaction-separator/")
(def step-order-tag-prefix "/molsketch/reaction-step-order/")
(def follow-participants-tag "/molsketch/reaction-follow-participants")
(def participant-tag-prefix "/molsketch/reaction-participant/")
(def unassigned-tag-prefix "/molsketch/reaction-unassigned/")
(def free-arrow-tag-prefix "/molsketch/reaction-free-arrow/")
(def condition-tag-prefix "/molsketch/reaction-condition/")
(def retro-roles-tag "/molsketch/reaction-retro-native-roles")
(def tag-prefix-bytes (into {} (map #(vector % (text/utf8 %)))
                            [separator-tag-prefix step-order-tag-prefix follow-participants-tag
                             participant-tag-prefix unassigned-tag-prefix condition-tag-prefix retro-roles-tag
                             free-arrow-tag-prefix routes/tag-prefix]))

(defn tag-name? [name]
  (some #(str/starts-with? name %) (keys tag-prefix-bytes)))

(defn- prefix-matches? [data prefix]
  (= prefix (vec (take (count prefix) data))))

(defn tag-bytes? [data]
  (some #(prefix-matches? data %) (vals tag-prefix-bytes)))

(defn- tag-suffix [object prefix]
  (when (= 0x8011 (:tag object))
    (let [data (get-in object [:properties 0x8])
          prefix (tag-prefix-bytes prefix)]
      (when (prefix-matches? data prefix)
        (apply str (map char (drop (count prefix) data)))))))

(defn- separator-tag [object]
  (when-let [suffix (tag-suffix object separator-tag-prefix)]
    (when-let [[_ step position] (re-matches #"([1-9][0-9]{0,9})(?:/([0-9]{1,10}))?" suffix)]
      {:step step :position (when position (js/Number position))})))

(defn- step-order-tag [object]
  (when-let [suffix (tag-suffix object step-order-tag-prefix)]
    (when-let [[_ scheme rank] (re-matches #"([1-9][0-9]{0,9})/([0-9]{1,10})" suffix)]
      [scheme (js/Number rank)])))

(defn- reaction-tag? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- tag-tree [name]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 name) 0xd00 [3 0] 0xd04 [1]}})

(defn- coordinate-mark [points]
  (mapv #(js/Math.round (* 100 %)) (mapcat identity points)))

(defn- matching-coordinates? [recorded current]
  (and (seq current) (= (count recorded) (count current))
       (every? #(<= % 1) (map #(abs (- %1 %2)) recorded current))))

(defn- free-arrow-tags [document schemes]
  (let [linked (into #{} (mapcat :arrows) (mapcat val schemes))]
    (for [[id {:keys [kind cdx-path free-reaction-arrow? from to]}] (:objects document)
          :when (and (= :arrow kind) from to (not (linked id))
                     ;; Preserve the absence of a step for arrows authored in Molsketch.
                     ;; Existing native objects carry their source semantics unless unlinked explicitly.
                     (or free-reaction-arrow? (nil? cdx-path)))]
      [id (str free-arrow-tag-prefix (str/join "/" (coordinate-mark [from to])))])))

(defn free-arrow-tag? [object {:keys [kind from to]}]
  (when (and (= :arrow kind) from to)
    (let [[suffix & others] (keep #(tag-suffix % free-arrow-tag-prefix) (:children object))]
      (and (empty? others) suffix
           (re-matches #"-?[0-9]{1,9}(?:/-?[0-9]{1,9}){3}" suffix)
           (matching-coordinates? (mapv js/Number (str/split suffix #"/"))
                                  (coordinate-mark [from to]))))))

(defn read-free-arrows [tree document]
  (into #{}
        (keep (fn [[id arrow]]
                (when (free-arrow-tag? (get-in tree (:cdx-path arrow)) arrow) id)))
        (:objects document)))

(defn- molecule-mark [document atoms]
  (let [points (map #(get-in document [:nodes % :pos]) atoms)
        xs (map first points) ys (map second points)]
    (coordinate-mark [[(apply min xs) (apply min ys)] [(apply max xs) (apply max ys)]])))

(defn- participant-tags [document representatives arrow {:keys [id reactants products]}]
  (let [prefix (str participant-tag-prefix id "/")
        ends ((juxt :from :to) (get-in document [:objects arrow]))]
    (cons [arrow (str prefix "a/" (count reactants) "/" (count products) "/" (str/join "/" (coordinate-mark ends)))]
          (mapcat (fn [code molecules]
                    (mapcat (fn [[rank atoms]]
                              (for [atom (distinct (map representatives atoms))]
                                [atom (str prefix code "/" rank)]))
                            (map-indexed vector molecules)))
                  ["r" "p"] [reactants products]))))

(defn- unassigned-tags [document schemes]
  (let [assigned (into #{} (mapcat m/step-atoms) (mapcat val schemes))]
    (for [atoms (m/components document) :when (not-any? assigned atoms)]
      [(apply min atoms) (str unassigned-tag-prefix (count atoms) "/" (str/join "/" (molecule-mark document atoms)))])))

(defn- free-caption-tags [document schemes]
  (let [assigned (into #{} (mapcat m/step-objects) (mapcat val schemes))]
    (for [[id {:keys [kind pos text overall-charge?] :as object}] (:objects document)
          :when (and (= :text kind) pos (not (str/blank? text)) (not (assigned id))
                     (not overall-charge?) (not (reactions/plus-sign? object))
                     (not (m/alternative-definition document [:objects id])))]
      [id (str unassigned-tag-prefix "t/" (hash text) "/" (str/join "/" (coordinate-mark [pos])))])))

(defn- condition-tags [document free-captions? {:keys [id arrows] :as step}]
  (let [[arrow] arrows
        ends ((juxt :from :to) (get-in document [:objects arrow]))
        prefix (str condition-tag-prefix id "/")
        entries (for [[role code] [[:above "u"] [:below "d"]]
                      [rank {:keys [object]}] (map-indexed vector (get step role))
                      :let [{:keys [kind pos]} (get-in document [:objects object])]
                      :when (and (= :text kind) pos)]
                  [object (str prefix code "/" rank "/" (str/join "/" (coordinate-mark [pos])))])]
    (when (and (= 1 (count arrows)) (every? some? ends))
      (let [coordinates (str/join "/" (coordinate-mark ends))]
        (concat (when (seq entries) (cons [arrow (str prefix "a/" coordinates)] entries))
                (when free-captions? [[arrow (str prefix "f/" coordinates)]]))))))

(defn- retro-step? [document {:keys [arrows]}]
  (and (seq arrows) (every? #(reactions/retrosynthetic? (get-in document [:objects %])) arrows)))

(defn- native-step [document step]
  ;; ChemDraw lists the tail participant first even on a retrosynthesis arrow.
  (cond-> step (retro-step? document step) reactions/reverse-step))

(defn- participant-tag-arrow [document step]
  (or (reactions/single-participant-arrow document step)
      (reactions/condition-only-arrow document step)))

(defn- tags-for-step [document representatives scheme rank ordered? tag-participants? free-captions?
                      {:keys [id arrows pluses follow-participants?] :as step}]
  (let [separator (str separator-tag-prefix id)
        arrow (participant-tag-arrow document step)]
    (concat (when ordered? (map #(vector % (str step-order-tag-prefix scheme "/" rank)) arrows))
            (when (retro-step? document step) (map #(vector % retro-roles-tag) arrows))
            (when-let [following-arrow (when follow-participants? (reactions/participant-arrow document step))]
              [[following-arrow follow-participants-tag]])
            (when (and arrow tag-participants?) (participant-tags document representatives arrow step))
            (condition-tags document free-captions? step)
            (when (seq pluses)
              (concat (map #(vector % separator) arrows)
                      (map-indexed #(vector %2 (str separator "/" %1)) pluses))))))

(defn- write-tags [tree document schemes {:keys [ordered participant-steps previous-steps previous-free-arrows]}]
  (let [representatives (when (seq participant-steps)
                          (into {} (for [atoms (m/components document), :let [head (apply min atoms)], id atoms] [id head])))
        free-captions (free-caption-tags document schemes)
        free-ids (into #{} (map first) free-captions)
        free-caption-steps
        (when (seq free-ids)
          (into #{}
                (keep (fn [{:keys [id] :as step}]
                        (when-let [arrow (reactions/single-straight-arrow document step)]
                          (let [before (previous-steps id)
                                old-conditions (mapcat #(get before %) m/reaction-condition-roles)]
                            ;; Protect authored notes and explicit unlinks. An unrelated edit to a
                            ;; native drawing should not give its existing steps new semantics.
                            (when (or (participant-steps id) (previous-free-arrows arrow)
                                      (some (comp free-ids :object) old-conditions))
                              id)))))
                (mapcat val schemes)))
        entries (for [[scheme steps] (sort-by key schemes)
                      [rank step] (map-indexed vector steps)
                      entry (tags-for-step document representatives scheme rank (ordered scheme) (participant-steps (:id step))
                                           (contains? free-caption-steps (:id step)) step)]
                  entry)
        tags (reduce (fn [index [id name]] (update index id (fnil conj []) name)) {}
                     (concat entries (free-arrow-tags document schemes) (when (seq free-caption-steps) free-captions)
                             (when (seq participant-steps) (unassigned-tags document schemes))))]
    (letfn [(visit [{:keys [id tag] :as object}]
              (update object :children (fn [children]
                                         (cond-> (into [] (comp (remove reaction-tag?) (map visit)) children)
                                           (or (#{0x8004 0x8006 0x8007 0x8008 0x8021 0x8027} tag)
                                               (arrow-curves/group? object))
                                           (into (map tag-tree) (distinct (tags id)))))))]
      (visit tree))))

(defn write-route-witnesses [tree document]
  (let [tags (group-by first (routes/tags document))]
    (letfn [(visit [{:keys [id tag children] :as object}]
              (let [labels (when (or (#{0x8004 0x8006 0x8007 0x8008 0x8021 0x8027} tag)
                                     (arrow-curves/group? object))
                             (tags id))
                    kept (into [] (comp (remove #(tag-suffix % routes/tag-prefix)) (map visit)) children)
                    updated (into kept (map (comp tag-tree second)) labels)]
                (if (= updated children) object (assoc object :children updated))))]
      (let [updated (visit tree)]
        (if (= tree updated) tree (dissoc updated :xml-original))))))

(defn- route-witnesses [tree index]
  (for [{:keys [id children]} (source/objects tree)
        tag children
        :let [suffix (tag-suffix tag routes/tag-prefix)]
        :when suffix
        :let [object (or (get-in index [:objects id]) (when (get-in index [:nodes id]) id))
              decoded (routes/decode suffix)]
        :when (and object decoded)]
    [object decoded]))

(defn project [tree document]
  (let [entries (for [page (source/objects tree) :when (= 0x8001 (:tag page))
                      object (source/objects page) :when (not= 0x8011 (:tag object))]
                  [object (:id page)])
        carrier-links (into {} (for [[group _] entries
                                    :let [id (arrow-curves/reaction-owner group (:objects document))]
                                    :when id
                                    carrier (arrow-curves/carrier-ids group)]
                                [carrier id]))]
    {:pages (into {} (map (fn [[object page]] [(:id object) page])) entries)
     :molecules (into {} (keep (fn [[{:keys [tag id] :as object} _]]
                                 (when (#{0x8002 0x8003} tag)
                                   (let [atoms (into [] (comp (filter #(= 0x8004 (:tag %)))
                                                              (map :id) (filter (:nodes document)))
                                                     (source/objects object))]
                                     (when (seq atoms) [id {:tag tag :atoms (vec (sort atoms))}]))))) entries)
     :objects (into carrier-links (keep (fn [[{:keys [id properties]} _]]
                               (let [rendered (if-let [superseded (get properties 0x13)] (cdx/integer superseded false) id)]
                                 (when (get-in document [:objects rendered]) [id rendered])))) entries)
     :nodes (:nodes document)
     :unsplit-fragments (:unsplit-fragments tree)}))

(defn native-ids [step role]
  (mapv #(cdx/integer (vec %) false) (partition 4 (get-in step [:properties (role-tags role)]))))

(defn read-step [index step]
  (let [{:keys [molecules objects nodes]} index
        condition (fn [id] (if-let [atoms (get-in molecules [id :atoms])] {:atoms atoms}
                              (when-let [object (objects id)] {:object object})))
        readers [[m/reaction-molecule-roles #(get-in molecules [% :atoms])]
                 [m/reaction-object-roles objects] [m/reaction-condition-roles condition]]
        annotations (for [role m/reaction-map-roles :let [ids (native-ids step role)]]
                      [role (when (and (even? (count ids)) (every? nodes ids)) (mapv vec (partition 2 ids)))])
        model (into {:id (:id step)} (concat (for [[roles reader] readers role roles]
                                               [role (mapv reader (native-ids step role))]) annotations))]
    (when (and (seq (:arrows model)) (m/step-assigned? model)
               (every? some? (vals model)) (every? #(every? some? %) (vals (dissoc model :id))))
      model)))

(defn- restore-separators [tree document index schemes]
  (let [marks (for [{:keys [id children]} (source/objects tree)
                    :let [rendered (get-in index [:objects id])
                          object (get-in document [:objects rendered])]
                    :when (or (= :arrow (:kind object)) (reactions/plus-sign? object))
                    child children :let [{:keys [step position] :as tag} (separator-tag child)]
                    :when (and tag (= (some? position) (reactions/plus-sign? object)))]
                (assoc tag :object rendered :key [(get-in index [:pages id]) step]))
        arrow-marks (group-by :object (remove :position marks))
        pluses (group-by :key (filter :position marks))
        claims (distinct (for [{:keys [id arrows]} (mapcat val schemes)
                               arrow arrows marker (get arrow-marks arrow)]
                           [(:key marker) id]))
        owners (group-by first claims)
        assignments (group-by second (keep #(when (= 1 (count %)) (first %)) (vals owners)))]
    (:schemes
     (m/map-scheme-steps (assoc document :schemes schemes)
                         (fn [{:keys [id] :as step}]
                           (let [[assignment] (assignments id)
                                 matches (distinct (map (juxt :position :object) (pluses (first assignment))))]
                             ;; An explicit entry wins. Duplicate native artwork can copy a tag;
                             ;; only restore a relationship that identifies one step and one sign per slot.
                             (cond-> step
                               (and (empty? (:pluses step)) (= 1 (count (assignments id)))
                                    (seq matches) (apply distinct? (map first matches))
                                    (apply distinct? (map second matches)))
                               (assoc :pluses (mapv second (sort-by first matches))))))))))

(defn- condition-shift [values points]
  (let [current (coordinate-mark points)]
    (when (and (= (count values) (count current))
               (every? #(re-matches #"-?[0-9]{1,9}" %) values))
      ;; Native endpoint rounding can fall on either side of the common translation.
      (let [offsets (mapv vec (partition 2 (map - current (map js/Number values))))
            shift (mapv #(/ % (count offsets)) (reduce (partial mapv +) offsets))]
        (when (every? #(matching-coordinates? shift %) offsets)
          shift)))))

(defn- condition-marks [tree document index]
  (for [{:keys [id children]} (source/objects tree)
        child children
        :let [suffix (tag-suffix child condition-tag-prefix)]
        :when suffix
        :let [[step kind & values] (str/split suffix #"/")
              object (get-in index [:objects id])
              {kind-in-drawing :kind :keys [pos from to]} (get-in document [:objects object])]
        :when (and step (re-matches #"[1-9][0-9]{0,9}" step))
        :let [mark (case kind
                     ("a" "f") (when (and (= :arrow kind-in-drawing) from to)
                                 (when-let [shift (condition-shift values [from to])]
                                   {:arrow object :shift shift :free? (= kind "f")}))
                     ("u" "d") (let [[rank & coordinates] values]
                                 (when (and (= :text kind-in-drawing) pos rank (re-matches #"[0-9]{1,10}" rank))
                                   (when-let [shift (condition-shift coordinates [pos])]
                                     {:object object :rank (js/Number rank) :role (if (= kind "u") :above :below)
                                      :shift shift})))
                     nil)]
        :when mark]
    (assoc mark :key [(get-in index [:pages id]) step])))

(defn- tagged-condition-steps [tree document index steps]
  (let [by-arrow (group-by (comp first :arrows) (filter #(= 1 (count (:arrows %))) steps))]
    (for [[[page] marks] (group-by :key (distinct (condition-marks tree document index)))
          :let [arrows (filter :arrow marks)
                [{owner :arrow :keys [shift]} & others] (distinct (map #(dissoc % :free?) arrows))
                [step & rest-steps] (by-arrow owner)]
          :when (and owner (empty? others) step (empty? rest-steps))]
      {:page page :shift shift :step step :free? (some :free? arrows) :captions (filter :object marks)})))

(defn- free-caption-marks [tree document index]
  (into {}
        (for [{:keys [id children]} (source/objects tree)
              :let [object (get-in index [:objects id])
                    {:keys [kind pos text]} (get-in document [:objects object])]
              :when (and (= :text kind) pos (string? text))
              :let [[tag & others] (keep #(tag-suffix % unassigned-tag-prefix) children)
                    [type fingerprint & values] (when tag (str/split tag #"/"))]
              :when (and (empty? others) (= type "t") (= fingerprint (str (hash text))))
              :let [shift (condition-shift values [pos])]
              :when shift]
          [object {:page (get-in index [:pages id]) :shift shift}])))

(defn- inferred-caption-links [document tagged notes]
  (into {}
        (for [[id [{:keys [page shift step free?]} & others]] (group-by (comp :id :step) tagged)
              :when (and free? page (empty? others) (reactions/single-straight-arrow document step))
              :let [extras (into #{}
                                 (keep (fn [{:keys [object]}]
                                         (let [note (notes object)]
                                           (when (and (= page (:page note)) (matching-coordinates? shift (:shift note)))
                                             object))))
                                 (mapcat step m/reaction-condition-roles))]
              :when (seq extras)]
          [id extras])))

(defn- missing-condition-links [steps marks]
  (let [step-role (juxt :step :role)
        slot (juxt :step :role :rank)
        slots (frequencies (map slot marks))
        candidates (group-by :object (filter #(= 1 (slots (slot %))) marks))
        assignments (for [step steps role (concat m/reaction-object-roles m/reaction-condition-roles)
                          object (case role
                                   (:above :below) (keep :object (step role))
                                   (step role))]
                      [object [(:id step) role]])
        assigned (update-vals (group-by first assignments) #(into #{} (map second) %))]
    (mapcat (fn [[object links]]
              (let [existing (get assigned object #{})
                    saved (into #{} (map step-role) links)]
                ;; Allow one caption to serve several steps. Preserve explicit native edits
                ;; if a placement conflicts with the matching saved positions.
                (when (and (apply distinct? (map :step links)) (set/subset? existing saved))
                  (remove (comp existing step-role) links))))
            candidates)))

(defn- restore-condition-order [step marks]
  ;; ChemDraw can enumerate unchanged captions in page order after a save.
  ;; Keep unmarked native entries in their slots, including molecular reagents.
  (reduce (fn [step [role marks]]
            (let [row (get step role)
                  rank (into {} (map (juxt :object :rank)) marks)
                  positions (keep-indexed #(when (rank (:object %2)) %1) row)]
              (if (and (= (count positions) (count rank) (count marks))
                       (apply distinct? (vals rank)))
                (let [ordered (sort-by (comp rank :object) (map row positions))]
                  (assoc step role (reduce (fn [row [position entry]] (assoc row position entry))
                                           row (map vector positions ordered))))
                step)))
          step (group-by :role marks)))

(defn- restore-conditions [tree document index schemes]
  (let [steps (mapcat val schemes)
        tagged (tagged-condition-steps tree document index steps)
        marks (for [{:keys [step shift captions]} tagged
                    ;; A native page translation moves the arrow and its caption together.
                    mark captions :when (matching-coordinates? shift (:shift mark))]
                (assoc mark :step (:id step)))
        matches (missing-condition-links steps marks)
        marks-by-step (group-by :step marks)
        by-step (group-by :step matches)
        insert (fn [step {:keys [object rank role]}]
                 (update step role (fn [entries]
                                     (let [slot (min (count entries) rank)]
                                       (into (conj (subvec entries 0 slot) {:object object})
                                             (subvec entries slot))))))
        inferred (inferred-caption-links document tagged (free-caption-marks tree document index))
        repair (fn [{:keys [id] :as step}]
                 (let [step (if-let [extras (inferred id)]
                              (reduce (fn [step role] (update step role #(filterv (comp not extras :object) %)))
                                      step m/reaction-condition-roles)
                              step)]
                   (-> (reduce insert step (sort-by :rank (by-step id)))
                       (restore-condition-order (marks-by-step id)))))]
    {:schemes (:schemes (m/map-scheme-steps (assoc document :schemes schemes) repair))
     :restored-captions (into #{} (map :object) matches)
     :free-captions (into #{} cat (vals inferred))}))

(defn- order-tags-by-arrow [tree index]
  (let [marks (for [{:keys [id children]} (source/objects tree)
                    :let [arrow (get-in index [:objects id])
                          page (get-in index [:pages id])]
                    :when (and arrow page)
                    child children :let [[scheme rank] (step-order-tag child)] :when scheme]
                [arrow [page scheme rank]])]
    (reduce (fn [result [arrow rank]] (update result arrow (fnil conj #{}) rank)) {} marks)))

(defn- tagged-route [entries]
  (let [routes (into #{} (mapcat #(map pop (:tags %))) entries)]
    (when (and (= 1 (count routes)) (every? #(= 1 (count (:tags %))) entries))
      (first routes))))

(defn- ordered-entries [entries]
  (when (tagged-route entries)
    (let [rank #(peek (first (:tags %)))]
      (when (= (set (map rank entries)) (set (range (count entries))))
        (sort-by rank entries)))))

(defn- connected-route? [steps]
  (let [participants (mapv #(into (reactions/molecule-sets % :reactants)
                                 (reactions/molecule-sets % :products)) steps)]
    (= 1 (count (m/coalesce-components participants participants)))))

(defn- restore-routes [tree index schemes]
  (let [by-arrow (order-tags-by-arrow tree index)
        groups (into {} (for [[scheme steps] schemes]
                          [scheme (mapv (fn [step] {:scheme scheme :step step
                                                  :tags (into #{} (mapcat by-arrow) (:arrows step))})
                                        steps)]))
        tagged (group-by tagged-route (vals groups))
        claimed (frequencies (for [entries (vals groups) entry entries tag (:tags entry)] (pop tag)))
        ordered (update-vals groups #(mapv :step (or (ordered-entries %) %)))]
    (reduce-kv (fn [{:keys [schemes] :as result} route groups]
                 (let [entries (when (and route (next groups)) (vec (mapcat identity groups)))
                       ranked (when (and entries (= (count entries) (claimed route))) (ordered-entries entries))
                       steps (mapv :step ranked)]
                   ;; ChemDraw can split an authored route. Rejoin only a complete, unique,
                   ;; same-page sequence whose native participants still connect the steps.
                   (if (and ranked (connected-route? steps))
                     {:schemes (assoc (apply dissoc schemes (map :scheme ranked)) (:scheme (first ranked)) steps)
                      :merged? true}
                     result)))
               {:schemes (when schemes ordered)} tagged)))

(defn- following-arrows [tree index]
  (into #{} (keep (fn [{:keys [id children]}]
                    (when (some #(= "" (tag-suffix % follow-participants-tag)) children)
                      (get-in index [:objects id]))))
        (source/objects tree)))

(defn- restore-following [tagged document schemes]
  (if (seq tagged)
    (update-vals schemes
                 (fn [steps]
                   (mapv #(cond-> %
                            (tagged (reactions/participant-arrow document %)) (assoc :follow-participants? true))
                         steps)))
    schemes))

(defn- participant-marks [tree document index]
  (for [{:keys [id children]} (source/objects tree)
        child children :let [suffix (tag-suffix child participant-tag-prefix)]
        :when suffix
        :let [[_ step kind rank-or-count products coordinates]
              (re-matches #"([1-9][0-9]{0,9})/([arp])/([0-9]{1,10})(?:/([0-9]{1,10})(?:/(-?[0-9]{1,9}(?:/-?[0-9]{1,9}){3}))?)?" suffix)
              arrow (get-in index [:objects id])
              number (js/Number rank-or-count)]
        :when step
        :let [mark (case kind
                     "a" (when (and products (= :arrow (get-in document [:objects arrow :kind])))
                           {:arrow arrow :counts [number (js/Number products)]
                            :coordinates (when coordinates (mapv js/Number (str/split coordinates #"/")))})
                     (when (and (nil? products) (get-in document [:nodes id]))
                       {:role (if (= "r" kind) :reactants :products) :rank number :atom id}))]
        :when mark]
    (assoc mark :key [(get-in index [:pages id]) step])))

(defn- tagged-molecules [document marks role expected]
  (let [tagged (group-by :rank (filter #(= role (:role %)) marks))]
    (when (and (pos? expected) (= expected (count tagged)) (every? tagged (range expected)))
      (let [molecules (mapv (fn [rank]
                              (vec (into (sorted-set) (mapcat #(m/component document (:atom %))) (tagged rank))))
                            (range expected))]
        (when (apply distinct? (mapcat identity molecules)) molecules)))))

(defn- marked-unassigned-atoms [tree document]
  (into #{}
        (mapcat (fn [{:keys [id children]}]
                  (when (contains? (:nodes document) id)
                    (let [marks (keep #(tag-suffix % unassigned-tag-prefix) children)
                          [size & recorded] (when (= 1 (count marks)) (str/split (first marks) #"/"))
                          atoms (when size (m/component document id))]
                      (when (and atoms (= (js/Number size) (count atoms))
                                 (matching-coordinates? (mapv js/Number recorded) (molecule-mark document atoms)))
                        atoms)))))
        (source/objects tree)))

(defn- covered-roles? [step expected]
  (every? #(set/subset? (set (mapcat identity (% step))) (set (mapcat identity (% expected))))
          m/reaction-molecule-roles))

(defn- extra-role-atoms [step expected]
  (set/difference (apply set/union (reactions/atom-roles step))
                  (apply set/union (reactions/atom-roles expected))))

(defn- inferred-additions? [step expected inferred]
  (let [extra (extra-role-atoms step expected)
        explicitly-used (concat (mapcat identity (reactions/mapped-pairs step))
                                (mapcat :atoms (mapcat step m/reaction-condition-roles)))]
    (and (seq extra) (covered-roles? expected step) (every? (or inferred #{}) extra)
         (not-any? extra explicitly-used))))

(defn- same-arrow-placement? [document id coordinates]
  (and (seq coordinates)
       (matching-coordinates? coordinates
                              (coordinate-mark ((juxt :from :to) (get-in document [:objects id]))))))

(defn- map-in-either-order? [roles [a b :as pair]]
  (or (reactions/valid-pair? roles pair) (reactions/valid-pair? roles [b a])))

(defn- route-map-moves [document entries]
  (for [{:keys [step expected]} entries
        :let [extra (extra-role-atoms step expected)
              roles (reactions/atom-roles step)]
        atoms (distinct (map set (reactions/mapped-pairs step)))
        :let [pair (vec (sort atoms))]
        :when (and (some extra pair) (not (map-in-either-order? roles pair)))
        :let [[destination & others] (filter #(map-in-either-order? (reactions/atom-roles (:expected %)) pair) entries)
              target (:step destination)]
        :when (and target (empty? others) (not= (:id step) (:id target))
                   (not-any? #(and (not= atoms (set %)) (some atoms %)) (reactions/mapped-pairs target)))]
    {:from (:id step) :to (:id target) :atoms atoms
     :inferred (into #{} (mapcat #(m/component document %)) (filter extra pair))}))

(defn- move-step-map [steps {:keys [from to atoms]}]
  (reduce (fn [steps role]
            (let [same? #(= atoms (set %))]
              (if-let [pair (some #(when (same? %) %) (get-in steps [from role]))]
                (cond-> (update-in steps [from role] #(filterv (complement same?) %))
                  (not-any? same? (get-in steps [to role])) (update-in [to role] conj pair))
                steps)))
          steps m/reaction-map-roles))

(defn- stable-tagged-routes [tree document index schemes by-arrow]
  (let [order (order-tags-by-arrow tree index)
        steps (mapcat val schemes)
        entries (for [{[id] :arrows :as step} steps
                      :let [matches (by-arrow id)
                            expected (first matches)]]
                  {:step step :expected expected :tags (into #{} (mapcat order) (:arrows step))
                   :stable? (and (= 1 (count (:arrows step)) (count matches))
                                 (covered-roles? expected step)
                                 (same-arrow-placement? document id (:coordinates expected)))})
        groups (group-by #(tagged-route [%]) entries)
        route-claims (frequencies (for [{:keys [tags]} entries tag tags] (pop tag)))]
    (keep (fn [[route entries]]
            (when (and route (= (count entries) (route-claims route)) (every? :stable? entries)
                       (connected-route? (map :expected entries)))
              (ordered-entries entries)))
          groups)))

(defn- restore-misplaced-maps [document schemes routes]
  (let [steps (mapcat val schemes)
        ;; ChemDraw may move a map to another step when an arrow is placed manually.
        ;; Only reassign an invalid pair within an unchanged, completely tagged route.
        moves (mapcat #(route-map-moves document %) routes)
        target-claims (frequencies (for [{:keys [to atoms]} moves atom atoms] [to atom]))
        moves (filter (fn [{:keys [to atoms]}] (every? #(= 1 (target-claims [to %])) atoms)) moves)]
    (if (seq moves)
      (let [adjusted (reduce move-step-map (into {} (map (juxt :id identity)) steps) moves)]
        {:schemes (update-vals schemes #(mapv (comp adjusted :id) %))
         :maps-moved? true
         :inferred (reduce (fn [seen {:keys [from inferred]}] (update seen from (fnil into #{}) inferred)) {} moves)})
      {:schemes schemes :inferred {}})))

(defn- recorded-route-atoms [routes]
  (into {}
        (mapcat (fn [entries]
                  (let [atoms (into #{} (mapcat (fn [{:keys [expected]}] (apply set/union (reactions/atom-roles expected)))) entries)]
                    ;; A newly assigned separator can indicate an explicit native edit.
                    (for [{:keys [step]} entries :when (empty? (:pluses step))]
                      [(:id step) atoms]))))
        routes))

(defn- restore-participants [tree document index schemes unassigned]
  (let [marks (vals (group-by :key (participant-marks tree document index)))
        candidates (for [group marks
                         :let [owners (distinct (filter :arrow group))]
                         :when (= 1 (count owners))
                         :let [{:keys [arrow counts coordinates]} (first owners)
                               [reactants products] (mapv (partial tagged-molecules document group)
                                                         m/reaction-molecule-roles counts)]
                         :when (and reactants products (not-any? (set reactants) products))]
                     {:arrow arrow :reactants reactants :products products :coordinates coordinates})
        by-arrow (group-by :arrow candidates)
        routes (stable-tagged-routes tree document index schemes by-arrow)
        route-atoms (recorded-route-atoms routes)
        {restored :schemes inferred :inferred :keys [maps-moved?]}
        (restore-misplaced-maps document schemes routes)]
    {:maps-moved? maps-moved?
     :schemes (update-vals restored
                           (fn [steps]
                             (mapv (fn [{[id] :arrows :as step}]
                                     (let [matches (by-arrow id)
                                           {:keys [coordinates] :as expected} (first matches)
                                           roles (select-keys expected m/reaction-molecule-roles)]
                                       ;; Keep any extra explicitly used by this step.
                                       (if (and (= 1 (count (:arrows step)) (count matches))
                                                (or (covered-roles? step roles)
                                                    (and (same-arrow-placement? document id coordinates)
                                                         (inferred-additions? step roles
                                                                              (set/union @unassigned
                                                                                         (inferred (:id step))
                                                                                         (route-atoms (:id step)))))))
                                         (merge step roles)
                                         step)))
                                   steps)))}))

(defn- orient-maps [step]
  (let [roles (reactions/atom-roles step)]
    (reactions/update-maps step
      (fn [pairs]
        (mapv (fn [[a b :as pair]]
                ;; ChemDraw can write the smaller ID first, even when it belongs to the product.
                (if (and (not (reactions/valid-pair? roles pair))
                         (reactions/valid-pair? roles [b a]))
                  [b a]
                  pair))
              pairs)))))

(defn- inferred-mechanism-step? [tree document {:keys [arrows] :as step}]
  (when (= 1 (count arrows))
    (let [{:keys [cdx-path anchors] :as arrow} (get-in document [:objects (first arrows)])
          source (get-in tree cdx-path)
          occupied (filter (comp seq step second) (map vector [:from :to] (reactions/endpoint-roles arrow)))
          attached? (fn [[end _]] (contains? anchors end))]
      (and (anchors/standalone-marked? source)
           (not-any? (comp seq step) (concat m/reaction-condition-roles m/reaction-map-roles [:pluses]))
           (some attached? occupied)
           (every? (fn [[end role :as side]]
                     (let [[kind id] (get-in anchors [end :item])
                           atom (case kind :nodes id :bonds (first (m/ends (get-in document [:bonds id]))) nil)
                           molecules (step role)]
                       (and (= 1 (count molecules))
                            (if (attached? side)
                              (and atom (= (set (first molecules)) (m/component document atom)))
                              ;; ChemDraw can assign a participant near an authored free end.
                              (and (= 1 (count anchors)) (anchors/same-standalone-placement? source arrow))))))
                   occupied)))))

(defn without-inferred-steps [tree ids]
  (if (empty? ids) tree
    (letfn [(visit [{:keys [id tag children] :as object}]
              (when-not (and (= 0x800e tag) (ids id))
                (let [remaining (into [] (keep visit) children)]
                  (when-not (and (= 0x800d tag) (seq children) (empty? remaining))
                    (assoc object :children remaining)))))]
      (visit tree))))

(defn- legacy-retro-roles? [document {:keys [arrows reactants products]} native-retros]
  (and (not-any? native-retros arrows) (seq reactants) (seq products)
       (let [{:keys [from to]} (get-in document [:objects (first arrows)])
             midpoint (v/scale (v/translate from to) 0.5)
             axis (v/displacement from to)
             projection #(v/inner-product axis (v/displacement midpoint (get-in document [:nodes % :pos])))]
         ;; Older Molsketch exports wrote chemical roles directly. Keep those assignments
         ;; when both sets of participants are clearly opposite the native convention.
         (and (every? (comp pos? projection) (mapcat identity reactants))
              (every? (comp neg? projection) (mapcat identity products))))))

(defn- inferred-free-step? [free-arrows {:keys [arrows] :as step}]
  ;; ChemDraw can infer a step from unchanged free arrows. An atom map signals an authored assignment.
  (and (seq arrows) (every? free-arrows arrows)
       (empty? (reactions/mapped-pairs step))))

(defn read-schemes [tree document free-arrows]
  (when-let [schemes (let [objects (source/objects tree)
                          schemes (filter #(= 0x800d (:tag %)) objects)]
                      (when (or (seq schemes) (some #(tag-suffix % routes/tag-prefix) objects))
                        schemes))]
    (let [index (project tree document)
          native-retros (into #{} (keep (fn [{:keys [id children]}]
                                          (when (some #(= "" (tag-suffix % retro-roles-tag)) children)
                                            (get-in index [:objects id])))) (source/objects tree))
          legacy? (volatile! false)
          models (into {} (keep (fn [{:keys [id children]}]
                                  (let [steps (mapv (fn [child]
                                                      (when (= 0x800e (:tag child))
                                                        (when-let [step (read-step index child)]
                                                          (if (and (retro-step? document step)
                                                                   (legacy-retro-roles? document step native-retros))
                                                            (do (vreset! legacy? true) step)
                                                            (native-step document step))))) children)]
                                    (when (and (seq steps) (every? some? steps)) [id steps])))) schemes)
          free-steps (filter (partial inferred-free-step? free-arrows) (mapcat val models))
          ignored (into (set (map :id free-steps))
                        (comp (filter (partial inferred-mechanism-step? tree document)) (map :id)) (mapcat val models))
          retained (:schemes (m/map-scheme-steps (assoc document :schemes models)
                                                 #(when-not (ignored (:id %)) %)))
          unassigned (delay (marked-unassigned-atoms tree document))
          following (following-arrows tree index)
          {restored-routes :schemes :keys [restored-arrows retired-steps reagent-records restored-condition-sides?]}
          (routes/restore document retained (route-witnesses tree index) unassigned free-steps following)
          separated (restore-separators tree document index (or restored-routes retained))
          {restored :schemes :keys [maps-moved?]} (restore-participants tree document index separated unassigned)
          ;; Judge missing reagents against the roles after removing inferred participants.
          {restored :schemes :keys [restored-reagent-atoms]} (if (seq reagent-records)
                                                             (routes/restore-reagents restored reagent-records)
                                                             {:schemes restored})
          restored (restore-following following document restored)
          {restored :schemes merged-routes? :merged?} (restore-routes tree index restored)
          {restored :schemes :keys [restored-captions free-captions]} (restore-conditions tree document index restored)
          raw (into {} (map (juxt :id identity)) (mapcat val models))
          corrected (into #{} (comp (remove #(covered-roles? (raw (:id %)) %)) (mapcat :arrows)
                                         (remove (or restored-arrows #{})))
                          (mapcat val restored))
          oriented (update-vals restored #(mapv orient-maps %))]
      {:schemes oriented :corrected-arrows corrected :restored-captions restored-captions :free-captions free-captions
       :restored-condition-sides? restored-condition-sides?
       :restored-reagent-atoms restored-reagent-atoms
       :merged-routes? (or merged-routes? (boolean (seq restored-arrows))) :restored-route-arrows restored-arrows
       :legacy-retro-roles? @legacy?
       :reoriented-maps? (or maps-moved? (not= oriented restored)) :ignored-reaction-steps (into ignored retired-steps)
       :kept-free-arrows (into #{} (mapcat :arrows) free-steps)})))

(defn- id-bytes [ids]
  (into [] (mapcat #(cdx/bytes % 4)) ids))

(defn redirect-arrows
  "Retarget steps to the visible arrows. A nil alias removes a deleted arrow."
  [tree aliases]
  (if (empty? aliases) tree
    (letfn [(visit [{:keys [tag children] :as object}]
              (let [arrows (when (= 0x800e tag) (native-ids object :arrows))
                    redirected (into [] (keep #(get aliases % %)) arrows)
                    remaining (into [] (keep visit) children)]
                (when-not (or (and (seq arrows) (empty? redirected))
                              (and (= 0x800d tag) (seq children) (empty? remaining)))
                  (cond-> object
                    (seq children) (assoc :children remaining)
                    (and (seq arrows) (not= arrows redirected))
                    (assoc-in [:properties (role-tags :arrows)] (id-bytes redirected))))))]
      (visit tree))))

(defn linked-circular-arrows [document]
  (into #{} (for [steps (vals (:schemes (m/retain-schemes document)))
                  :when (next steps)
                  step steps
                  :let [id (reactions/single-participant-arrow document step)]
                  :when (get-in document [:objects id :arc])]
              id)))

(defn write-map-order [tree document]
  (let [steps (into {} (map (fn [step] [(:id step) (native-step document step)]))
                    (mapcat val (:schemes document)))]
    (letfn [(visit [{:keys [id tag children] :as object}]
              (if-let [step (when (= 0x800e tag) (steps id))]
                (reduce (fn [object role]
                          (let [ids (mapcat identity (get step role))]
                            (if (= ids (native-ids object role)) object
                              (assoc-in object [:properties (role-tags role)] (id-bytes ids)))))
                        object m/reaction-map-roles)
                (cond-> object (seq children) (update :children #(mapv visit %)))))]
      (visit tree))))

(defn participant-ids [index atoms]
  (let [molecules (:molecules index)
        exact (sort-by (fn [[id {:keys [tag]}]] [(if (= tag 0x8003) 0 1) id])
                       (filter (fn [[_ molecule]] (= atoms (:atoms molecule))) molecules))]
    (if-let [[id _] (first exact)] [id]
      (let [wanted (set atoms)
            fragments (sort (keep (fn [[id {:keys [tag atoms]}]]
                                    (when (and (= tag 0x8003) (every? wanted atoms)) id)) molecules))
            represented (mapcat #(get-in molecules [% :atoms]) fragments)]
        (if (and (= (count atoms) (count represented)) (= wanted (set represented))) fragments
          (let [blocked? (some #(some wanted (get-in molecules [% :atoms])) (:unsplit-fragments index))]
            (throw (ex-info (if blocked?
                              "Independent ChemDraw metadata prevents splitting a reaction participant. Save a MolSketch drawing to retain the edit."
                              "A reaction participant does not match a complete ChemDraw fragment")
                            {:atoms atoms}))))))))

(defn step-tree [index step original]
  (if (and original (= (dissoc step :follow-participants? :detached-participant) (read-step index original))) original
    (let [participant #(participant-ids index %)
          condition #(if-let [atoms (:atoms %)] (participant atoms) [(:object %)])
          writers [[m/reaction-molecule-roles #(mapcat participant %)]
                   [m/reaction-object-roles identity] [m/reaction-condition-roles #(mapcat condition %)]
                   [m/reaction-map-roles #(mapcat identity %)]]
          properties (into {} (for [[roles encode] writers role roles :let [ids (seq (encode (get step role)))] :when ids]
                                [(role-tags role) (id-bytes ids)]))]
      (update (or original {:tag 0x800e :id (:id step) :children []}) :properties
              #(merge (apply dissoc % (vals role-tags)) properties)))))

(defn write-schemes [tree document old-schemes arrange]
  (let [schemes (:schemes (m/retain-schemes document))]
    (if-not (or (seq schemes) (seq old-schemes))
      (let [arranged (arrange tree)]
        (if (seq (free-arrow-tags document schemes)) (write-tags arranged document schemes nil) arranged))
      (let [previous-steps (into {} (map (juxt :id identity)) (mapcat val old-schemes))
            originals (into {} (keep #(when (and (= 0x800d (:tag %))
                                                (or (contains? old-schemes (:id %))
                                                    (some (comp previous-steps :id) (:children %))))
                                       [(:id %) %]))
                            (source/objects tree))
            templates (into {} (map (juxt :id identity)) (mapcat :children (vals originals)))
            without-schemes (fn without-schemes [object]
                              (update object :children #(into [] (comp (remove (fn [child] (originals (:id child))))
                                                                            (map without-schemes)) %)))
            arranged (arrange (without-schemes tree))
            index (project arranged document)
            previous-order (order-tags-by-arrow arranged index)
            previous-participants (into #{} (keep :arrow) (participant-marks arranged document index))
            previous-free-arrows (into #{} (comp (filter :free?) (keep :arrow)) (condition-marks arranged document index))
            roles #(select-keys % m/reaction-molecule-roles)
            participant-steps (into #{} (keep (fn [{:keys [id arrows follow-participants?] :as step}]
                                                 (when (and (participant-tag-arrow document step)
                                                            (or follow-participants? (some previous-participants arrows)
                                                                (not= (roles step) (roles (previous-steps id)))
                                                                (and (reactions/condition-only-arrow document step)
                                                                     (not= (select-keys step m/reaction-condition-roles)
                                                                           (select-keys (previous-steps id) m/reaction-condition-roles)))))
                                                   id))) (mapcat val schemes))
            ;; An unrelated edit to imported native artwork need not add any order tags.
            ordered (into #{} (keep (fn [[id steps]]
                                      (when (and (> (count steps) 1)
                                                 (or (not= (mapv :id steps) (mapv :id (get old-schemes id)))
                                                     (some previous-order (mapcat :arrows steps))))
                                        id))) schemes)
            output (for [[id steps] (sort-by key schemes)
                         :let [original (originals id)
                               slots (vec (sort (keep :xml-index (:children original))))
                               children (mapv (fn [i step]
                                                (let [child (dissoc (step-tree index (native-step document step)
                                                                              (templates (:id step))) :xml-index)]
                                                  (if-let [slot (get slots i)] (assoc child :xml-index slot) child)))
                                              (range) steps)
                               pages (set (map (:pages index) (mapcat source/references children)))]]
                     (do
                       (when-not (and (= 1 (count pages)) (some? (first pages)))
                         (throw (ex-info "A reaction scheme must fit on one ChemDraw page" {:scheme id})))
                       [(first pages)
                        (-> (or original {:tag 0x800d :id id :properties {}})
                            (assoc :children children) (dissoc :xml-index))]))
            by-page (group-by first output)]
        (letfn [(visit [object]
                  (if (= 0x8001 (:tag object))
                    (update object :children into (map second (by-page (:id object))))
                    (update object :children #(mapv visit %))))]
          (write-tags (visit arranged) document schemes {:ordered ordered :participant-steps participant-steps
                                                        :previous-steps previous-steps
                                                        :previous-free-arrows previous-free-arrows}))))))
