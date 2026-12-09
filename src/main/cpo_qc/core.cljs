(ns cpo-qc.core
  (:require [clojure.set]
            [reagent.core :as r]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :as ag-grid-community]
            [cpo-qc.components :as c]
            [cpo-qc.requests :as requests]))

(defonce db (r/atom {}))

(def app-version "v0.2.0")

(def default-qc-thresholds
  "Used until (or if) data/qc_thresholds.json loads."
  {:min_megabases_short 50
   :min_assembly_n50 10000})

(defn incorporate-run
  "Incorporate a run into a list of runs. If the run is already in the list,
   Add its analysis type to the existing entry."
  [acc run]
  (let [run-id (:run_id run)
        existing-run (get acc run-id)
        run-analysis-type (:analysis_type run)
        run-transformed (-> run
                            (assoc :analysis_types #{run-analysis-type})
                            (dissoc :analysis_type))]
    (if existing-run
      (update-in acc [run-id :analysis_types] conj run-analysis-type)
      (assoc acc run-id run-transformed))))

(defn de-duplicate-sequencing-runs
  "De-duplicate sequencing runs by run id."
  [sequencing-runs]
  (->> sequencing-runs
       (reduce incorporate-run {})
       vals))

;; Data loading
;;
;; Every load goes through `requests/fetch-json!`, which records progress
;; and failures under :requests in the db (see cpo-qc.requests).

(defn records?
  "True if `x` is a sequence of maps, the shape of every QC data file."
  [x]
  (and (sequential? x) (every? map? x)))

(defn nested-records?
  "True if `x` is a list of lists, e.g. [[{...} {...}]]."
  [x]
  (and (sequential? x) (seq x) (every? sequential? x)))

(defn unnest-records
  "TEMPORARY WORKAROUND: the backend currently writes plasmid QC files as a
  list wrapped in a list, [[{...} {...}]]. Flatten one level so they read
  as [{...} {...}]. Flat lists are returned unchanged, so this keeps
  working once the backend is fixed, and can be removed after that."
  [x]
  (if (nested-records? x)
    (vec (apply concat x))
    x))

(defn sequencing-runs?
  [x]
  (and (records? x) (every? :run_id x)))

(defn load-qc-thresholds
  "Load qc thresholds data and store it in the app db."
  []
  (requests/fetch-json! db "data/qc_thresholds.json"
                        {:label "QC thresholds (using built-in defaults)"
                         :valid? map?
                         :on-success #(swap! db assoc :qc-thresholds %)}))

(defn load-mlst-scheme-species-name-lookup
  "Load mlst scheme species name lookup data and store it in the app db."
  []
  (requests/fetch-json! db "data/mlst_scheme_species_name_lookup.json"
                        {:label "MLST species names"
                         :valid? map?
                         :on-success #(swap! db assoc :species-name-by-mlst-scheme %)}))

(defn load-sequencing-runs
  "Load sequencing runs data and store it in the app db."
  []
  (requests/fetch-json! db "data/sequencing_runs.json"
                        {:label "Sequencing runs"
                         :valid? sequencing-runs?
                         :tags {:kind :sequencing-runs}
                         :on-success #(swap! db assoc :sequencing-runs (de-duplicate-sequencing-runs %))}))

(defn analysis-types-for-run
  [db-state run-id]
  (:analysis_types (first (filter #(= run-id (:run_id %)) (:sequencing-runs db-state)))))

(defn load-library-qc
  "Load library qc data for a given run id and store it in the app db."
  [run-id]
  (doseq [analysis-type (analysis-types-for-run @db run-id)]
    (requests/fetch-json! db (str "data/library-qc/" run-id "_" analysis-type "_library_qc.json")
                          {:label (str "Library QC for " run-id " (" analysis-type ")")
                           :valid? records?
                           :tags {:kind :library-qc :run-id run-id}
                           :on-success #(swap! db assoc-in [:library-qc run-id analysis-type] %)})))

(defn load-plasmid-qc
  "Load plasmid qc data for a given run id and store it in the app db.
  Not every run has plasmid QC, so a missing file isn't treated as an error."
  [run-id]
  (doseq [analysis-type (analysis-types-for-run @db run-id)]
    (requests/fetch-json! db (str "data/plasmid-qc/" run-id "_" analysis-type "_plasmid_qc.json")
                          {:label (str "Plasmid QC for " run-id " (" analysis-type ")")
                           :valid? (comp records? unnest-records)
                           :optional? true
                           :tags {:kind :plasmid-qc :run-id run-id}
                           :on-success (fn [body]
                                         (when (nested-records? body)
                                           (js/console.warn "Plasmid QC file for" run-id analysis-type
                                                            "is a nested list; flattening it (see unnest-records)."))
                                         (swap! db assoc-in [:plasmid-qc run-id analysis-type] (unnest-records body)))})))

;; Event handlers

(defn get-selected-rows
  "Get selected rows from event object. e is the event object, with type: selectionChanged."
  [^js e]
  (map (fn [^js node] (js->clj (.-data node) :keywordize-keys true))
       (.getSelectedNodes (.-api e))))

(defn run-selected
  "Run selected event handler. e is the event object, with type: selectionChanged.
  Loads QC data for any runs that weren't already selected."
  [e]
  (let [previously-selected-run-ids (:selected-run-ids @db)
        currently-selected-run-ids (map :run_id (get-selected-rows e))
        newly-selected-run-ids (clojure.set/difference (set currently-selected-run-ids)
                                                       (set previously-selected-run-ids))]
    (doseq [run-id newly-selected-run-ids]
      (load-library-qc run-id)
      (load-plasmid-qc run-id))
    (swap! db assoc :selected-run-ids currently-selected-run-ids)))

(defn restore-run-selection
  "Select the runs recorded in the db once the runs grid has rows. The grid
  forgets its selection when it remounts (in development, Reagent remounts
  the whole app on every hot reload), and this keeps the checkboxes in step
  with the QC tables. Selects them in one call so there's a single
  selectionChanged event."
  [^js e]
  (let [selected-run-ids (set (:selected-run-ids @db))
        api (.-api e)
        nodes #js []]
    (when (seq selected-run-ids)
      (.forEachNode api (fn [^js node]
                          (when (contains? selected-run-ids (.-id node))
                            (.push nodes node))))
      (.setNodesSelected api #js {:nodes nodes :newValue true}))))

;; Row data for tables

(defn bases-to-megabases
  "Convert a count of bases to megabases, rounded to 2 decimal places.
  Missing values stay missing rather than becoming 0."
  [n]
  (when (number? n)
    (/ (js/Math.round (/ n 10000)) 100)))

(defn selected-runs-qc
  "All QC records under `qc-key` (:library-qc or :plasmid-qc) for the
  selected runs, across every analysis type."
  [db-state qc-key]
  (->> (select-keys (get db-state qc-key) (:selected-run-ids db-state))
       vals
       (mapcat vals)
       (apply concat)))

(defn library-qc-row-data [db-state]
  (let [species-name-by-mlst-scheme (get db-state :species-name-by-mlst-scheme {})]
    (->> (selected-runs-qc db-state :library-qc)
         (map #(assoc % :inferred_species_name (get species-name-by-mlst-scheme (keyword (:mlst_scheme %)))))
         (map #(update % :num_bases_short bases-to-megabases))
         (map #(update % :num_bases_long bases-to-megabases))
         (map #(update % :assembly_length bases-to-megabases)))))

(defn plasmid-qc-row-data [db-state]
  (selected-runs-qc db-state :plasmid-qc))

(defn qc-thresholds [db-state]
  (let [thresholds (merge default-qc-thresholds (:qc-thresholds db-state))]
    {:min-megabases-short (:min_megabases_short thresholds)
     :min-assembly-n50 (:min_assembly_n50 thresholds)}))

;; Loading and empty states

(defn runs-no-rows-message [db-state]
  (if (= :error (get-in db-state [:requests "data/sequencing_runs.json" :status]))
    "Sequencing runs couldn't be loaded (see the message above)"
    "No sequencing runs"))

(defn qc-no-rows-message
  "What to show in an empty QC table. `what` names the data, e.g. \"library QC\"."
  [db-state what]
  (if (empty? (:selected-run-ids db-state))
    "Select one or more runs to see QC results"
    (str "No " what " for the selected runs")))

(defn qc-loading?
  "True while any `kind` (:library-qc or :plasmid-qc) request for a
  selected run is still in flight."
  [db-state kind]
  (requests/loading? db-state {:kind kind :run-id (set (:selected-run-ids db-state))}))

(defn dismiss-error! [url]
  (swap! db requests/dismiss url))

;; Layout
;;
;; The page is a flex column (.app in style.css): the header and any error
;; banner take the height they need and .app-body fills the rest. Inside the
;; body, resizable panels (also flexbox under the hood) put the runs table on
;; the left and stack the library and plasmid QC tables on the right. Each
;; panel has its own error boundary, so a rendering bug in one table leaves
;; the others working.

(defn app
  "Root component."
  []
  (let [db-state @db]
    [:div.app
     [c/header app-version]
     [c/error-banner {:errors (requests/errors db-state)
                      :on-dismiss dismiss-error!}]
     [:div.app-body
      [c/panel-group {:orientation "horizontal" :style {:height "100%"}}

       [c/panel {:id "runs"
                 ;; Wide enough for a full i100 run ID; keeps its width
                 ;; when the window is resized.
                 :defaultSize "400px"
                 :minSize "200px"
                 :groupResizeBehavior "preserve-pixel-size"}
        [c/error-boundary
         [c/sequencing-runs-table {:row-data (:sequencing-runs db-state)
                                   :loading? (requests/loading? db-state {:kind :sequencing-runs})
                                   :no-rows-message (runs-no-rows-message db-state)
                                   :on-first-data-rendered restore-run-selection
                                   :on-selection-changed run-selected}]]]

       [c/resize-handle]

       [c/panel {:id "qc" :minSize "30"}
        [c/panel-group {:orientation "vertical"}
         [c/panel {:id "library-qc" :defaultSize "50" :minSize "10"}
          [c/error-boundary
           [c/library-qc-table {:row-data (library-qc-row-data db-state)
                                :qc-thresholds (qc-thresholds db-state)
                                :loading? (qc-loading? db-state :library-qc)
                                :no-rows-message (qc-no-rows-message db-state "library QC")}]]]
         [c/resize-handle]
         [c/panel {:id "plasmid-qc" :minSize "10"}
          [c/error-boundary
           [c/plasmid-qc-table {:row-data (plasmid-qc-row-data db-state)
                                :loading? (qc-loading? db-state :plasmid-qc)
                                :no-rows-message (qc-no-rows-message db-state "plasmid QC")}]]]]]]]]))

;;

(defonce root
  (when (exists? js/document)
    (rdomc/create-root (.getElementById js/document "app"))))

(defn render
  "Render the app into the root app div."
  []
  (rdomc/render root [app]))

(defn ^:dev/after-load re-render
  "Hot-reload hook called by shadow-cljs after code changes.
  Re-renders from root so that new component definitions take effect.
  State is preserved because it lives in `defonce` app state db atom."
  []
  (render))

(defn ^:export init
  "Exported entry point called by shadow-cljs on page load."
  []
  (.registerModules ag-grid-community/ModuleRegistry #js [ag-grid-community/AllCommunityModule])
  (load-qc-thresholds)
  (load-mlst-scheme-species-name-lookup)
  (load-sequencing-runs)
  (render))

(comment)
