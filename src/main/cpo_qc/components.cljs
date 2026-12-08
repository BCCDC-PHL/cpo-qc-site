(ns cpo-qc.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state and data loading live in
  `covid-qc.core`."
  (:require [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [ag-charts-react :refer [AgCharts]]
            [react-resizable-panels :refer [Group Panel Separator]]
            [cpo-qc.run-id :as run-id]))


(def ag-grid-react (r/adapt-react-class AgGridReact))

(def ag-charts (r/adapt-react-class AgCharts))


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
