(ns cpo-qc.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state and data loading live in
  `cpo-qc.core`."
  (:require [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [react-resizable-panels :refer [Group Panel Separator]]
            [cpo-qc.run-id :as run-id]))

(def ag-grid-react (r/adapt-react-class AgGridReact))

;; Resizable layout
;;
;; Thin wrappers around react-resizable-panels. A `panel-group` lays out its
;; `panel` children in a row (:orientation "horizontal") or column
;; ("vertical"); put a `resize-handle` between panels to let users drag
;; the boundary. Panel sizes given as strings are percentages.

(def panel-group (r/adapt-react-class Group))

(def ^:private panel* (r/adapt-react-class Panel))

(defn panel
  "A resizable panel. Its content is given the panel's full height so
  tables and charts inside can size themselves with height: 100%."
  [props & children]
  (into [panel* (update props :style #(merge {:height "100%"} %))] children))

(def separator (r/adapt-react-class Separator))

(defn resize-handle []
  [separator {:className "resize-handle"}])

;; Header

(defn header
  "Page header: title and app version on the left, logo on the right.
  Styled by the .app-header rules in style.css."
  [app-version]
  [:header.app-header
   [:div.app-title
    [:h1 "CPO QC"]
    [:span.app-version app-version]]
   [:img {:src "images/bccdc_logo.svg" :alt "BCCDC logo" :height "48px"}]])

;; Errors

(defn error-banner
  "Lists data files that failed to load, each with Retry and Dismiss.
  `errors` is a seq of [url request] pairs (see cpo-qc.requests/errors).
  Renders nothing when there are no errors."
  [{:keys [errors on-dismiss]}]
  (when (seq errors)
    [:div.error-banner {:role "alert"}
     (for [[url {:keys [label message retry]}] errors]
       ^{:key url}
       [:div.error-banner-item
        [:span [:strong "Couldn't load " label ": "] message]
        [:span.error-banner-actions
         [:button {:on-click retry} "Retry"]
         [:button {:on-click #(on-dismiss url) :aria-label "Dismiss"} "\u00d7"]]])]))

(def error-boundary
  "Catches errors thrown while rendering its children, so a bug in one panel
  shows a message there instead of blanking the whole page.

  The error has to live in React state set by getDerivedStateFromError:
  React re-renders the boundary straight after that, before
  componentDidCatch runs, so anything set later is too late."
  (r/create-class
   {:display-name "ErrorBoundary"
    :get-derived-state-from-error (fn [e] #js {:error e})
    :component-did-catch (fn [_this e _info]
                           (js/console.error "Render error caught by boundary" e))
    :reagent-render
    (fn [& children]
      (let [^js this (r/current-component)
            ^js state (.-state this)
            error (when state (.-error state))]
        (if error
          [:div.panel-error
           [:p [:strong "Something went wrong displaying this panel."]]
           [:p.panel-error-detail (str (or (ex-message error) (.-message ^js error) error))]
           [:button {:on-click #(.setState this #js {:error nil})} "Try again"]]
          (into [:<>] children))))}))

;; ID cells
;;
;; IDs like 20251201_SH01234_0012_ASC2104829-SC3 contain a "-", which the
;; browser treats as a word break, so double-clicking only selects part of
;; the ID. These cells select the whole ID on double-click instead, and can
;; show a button that copies it.

(defn- select-contents!
  "Select all the text inside DOM element `el`."
  [el]
  (some-> (js/window.getSelection) (.selectAllChildren el)))

(defn- copy-button
  "Copies `text` to the clipboard and briefly shows a tick. Needs a secure
  context (https or localhost); clipboard failures fall back to selecting
  the text so the user can press Ctrl+C."
  [text select-fallback!]
  (let [copied? (r/atom false)]
    (fn [text select-fallback!]
      [:button.copy-button
       {:type "button"
        :title "Copy to clipboard"
        :aria-label (str "Copy " text)
        :on-click (fn [e]
                    (.stopPropagation e)
                    (-> (js/navigator.clipboard.writeText text)
                        (.then (fn []
                                 (reset! copied? true)
                                 (js/setTimeout #(reset! copied? false) 1500)))
                        (.catch (fn [_] (select-fallback!)))))}
       (if @copied? "\u2713" "\u29c9")])))

(defn- id-cell
  [{:keys [value copy-button?]}]
  (let [text-el (atom nil)
        select! #(some-> @text-el select-contents!)]
    [:span.id-cell
     [:span.id-cell-text {:ref #(reset! text-el %)
                          :on-double-click select!}
      value]
     (when (and copy-button? value js/navigator.clipboard)
       [copy-button value select!])]))

(defn id-cell-renderer
  "Returns a cellRenderer for ID columns: double-clicking selects the whole
  ID. With `copy-button?`, a copy button appears when the row is hovered."
  [& {:keys [copy-button?]}]
  (fn [^js params]
    (r/as-element [id-cell {:value (.-value params)
                            :copy-button? copy-button?}])))

;; Tables

(def default-col-def
  ;; :minWidth stops sizeColumnsToFit squeezing headers into unreadable
  ;; stubs in a narrow table; it scrolls sideways instead.
  {:minWidth 100
   :sortable true
   :resizable true
   :filter true
   :floatingFilter true})

(defn- table
  "An ag-grid table that fills its container. `opts` is merged over the
  defaults shared by every table on the page. `loading?` shows ag-grid's
  loading overlay; `no-rows-message` is shown when there are no rows;
  `on-first-data-rendered` is called with the grid event once rows appear."
  [{:keys [loading? no-rows-message on-first-data-rendered]} opts]
  [:div {:class "ag-theme-balham"
         :style {:height "100%"}}
   [ag-grid-react
    (merge {:loading (boolean loading?)
            :overlayNoRowsTemplate (or no-rows-message "No rows")
            :defaultColDef default-col-def
            :theme "legacy"
            :pagination false
            :enableCellTextSelection true
            :onFirstDataRendered (fn [^js e]
                                   (.sizeColumnsToFit (.-api e))
                                   (when on-first-data-rendered (on-first-data-rendered e)))
            :onGridSizeChanged (fn [^js e] (.sizeColumnsToFit (.-api e)))}
           opts)]])

(def sequencing-runs-table-column-defs
  [{:field "run_id"
    :headerName "Run ID"
    :minWidth 200
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer :copy-button? true)
    :tooltipField "run_id"
    :comparator run-id/compare-run-ids
    :sort "desc"}])

(defn sequencing-runs-table
  "Sequencing runs table. Multiple runs may be selected.
  Also takes :loading?, :no-rows-message and :on-first-data-rendered
  (see `table`)."
  [{:keys [row-data on-selection-changed] :as props}]
  [table props
   {:columnDefs sequencing-runs-table-column-defs
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -run_id))
    :tooltipShowMode "whenTruncated"
    :rowSelection {:mode "multiRow"
                   :checkboxes true
                   :headerCheckbox true
                   :selectAll "filtered"}
    :onSelectionChanged on-selection-changed}])

(def failed-qc-style
  "Cell style for values that fail a QC threshold."
  #js {:backgroundColor "#e6675e"})

(defn below-threshold-style
  "Returns a cellStyle function that highlights numeric cells whose value
  is below `threshold`. Blank cells are left alone."
  [threshold]
  (fn [^js params]
    (let [value (.-value params)]
      (when (and (some? value) (< (js/Number value) threshold))
        failed-qc-style))))

(defn library-qc-table-column-defs
  [{:keys [min-megabases-short min-assembly-n50]}]
  [{:field "library_id"
    :headerName "Library ID"
    :maxWidth 200
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer)
    :pinned "left"
    :sort "desc"}

   {:field "assembly_type"
    :headerName "Assembly Type"
    :headerTooltip "Assembly Type"
    :maxWidth 172
    :filter "agTextColumnFilter"}

   {:field "inferred_species_name"
    :headerName "Inferred Species"
    :headerTooltip "Inferred Species"
    :maxWidth 200
    :filter "agTextColumnFilter"}

   {:field "num_bases_short"
    :type "numericColumn"
    :headerName "Megabases Short"
    :headerTooltip "Megabases from Short Reads"
    :maxWidth 200
    :filter "agNumberColumnFilter"
    :cellStyle (below-threshold-style min-megabases-short)}

   {:field "num_bases_long"
    :type "numericColumn"
    :headerName "Megabases Long"
    :headerTooltip "Megabases from Long Reads"
    :maxWidth 200
    :filter "agNumberColumnFilter"}

   {:field "assembly_length"
    :type "numericColumn"
    :headerName "Assembly Length (Mb)"
    :headerTooltip "Assembly Length"
    :maxWidth 220
    :filter "agNumberColumnFilter"}

   {:field "assembly_num_contigs"
    :type "numericColumn"
    :headerName "Num. Contigs"
    :headerTooltip "Number of Contigs"
    :maxWidth 200
    :filter "agNumberColumnFilter"}

   {:field "assembly_N50"
    :type "numericColumn"
    :headerName "Assembly N50"
    :headerTooltip "Assembly N50"
    :maxWidth 200
    :filter "agNumberColumnFilter"
    :cellStyle (below-threshold-style min-assembly-n50)}

   {:field "mlst_scheme"
    :headerName "MLST Scheme"
    :headerTooltip "MLST Scheme"
    :maxWidth 200
    :filter "agTextColumnFilter"}

   {:field "mlst_sequence_type"
    :headerName "MLST Type"
    :headerTooltip "MLST Sequence Type"
    :maxWidth 200
    :filter "agTextColumnFilter"}])

(defn library-qc-table
  "Library QC for the selected runs. `qc-thresholds` holds
  :min-megabases-short and :min-assembly-n50, used to highlight failing cells."
  [{:keys [row-data qc-thresholds] :as props}]
  [table props
   {:columnDefs (library-qc-table-column-defs qc-thresholds)
    :rowData row-data}])

(def plasmid-qc-table-column-defs
  [{:field "library_id"
    :headerName "Library ID"
    :maxWidth 200
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer)
    :pinned "left"
    :sort "desc"}

   {:field "assembly_type"
    :headerName "Assembly Type"
    :headerTooltip "Assembly Type"
    :maxWidth 172
    :filter "agTextColumnFilter"}

   {:field "mob_suite_primary_cluster_id"
    :headerName "Primary Plasmid Cluster"
    :maxWidth 200
    :filter "agTextColumnFilter"}

   {:field "mob_suite_secondary_cluster_id"
    :headerName "Secondary Plasmid Cluster"
    :maxWidth 200
    :filter "agTextColumnFilter"}

   {:field "resistance_gene_name"
    :headerName "Resistance Gene"
    :maxWidth 200
    :filter "agTextColumnFilter"}

   {:field "resistance_gene_identity"
    :headerName "Gene Identity (%)"
    :type "numericColumn"
    :maxWidth 200
    :filter "agNumberColumnFilter"}

   {:field "plasmid_reconstruction_size"
    :headerName "Plasmid Size"
    :headerTooltip "Plasmid Reconstruction Size"
    :type "numericColumn"
    :maxWidth 200
    :filter "agNumberColumnFilter"}

   {:field "num_contigs_in_plasmid_reconstruction"
    :headerName "Num. Contigs"
    :headerTooltip "Num. Contigs in Plasmid Reconstruction"
    :type "numericColumn"
    :maxWidth 200
    :filter "agNumberColumnFilter"}

   {:field "closest_db_plasmid"
    :headerName "Closest DB Plasmid"
    :maxWidth 200
    :filter "agTextColumnFilter"}

   {:field "closest_db_plasmid_breadth_coverage_above_depth_threshold"
    :headerName "Coverage Above 10x (%)"
    :type "numericColumn"
    :maxWidth 200
    :filter "agNumberColumnFilter"}])

(defn plasmid-qc-table
  "Plasmid QC for the selected runs."
  [{:keys [row-data] :as props}]
  [table props
   {:columnDefs plasmid-qc-table-column-defs
    :rowData row-data}])
