(ns cpo-qc.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [cpo-qc.core :as core]))


(deftest de-duplicate-sequencing-runs-test
  (testing "runs with several analysis types collapse to one row"
    (is (= [{:run_id "R1" :analysis_types #{"short" "hybrid"}}
            {:run_id "R2" :analysis_types #{"short"}}]
           (sort-by :run_id
                    (core/de-duplicate-sequencing-runs
                     [{:run_id "R1" :analysis_type "short"}
                      {:run_id "R1" :analysis_type "hybrid"}
                      {:run_id "R2" :analysis_type "short"}]))))))


(deftest bases-to-megabases-test
  (is (= 12.35 (core/bases-to-megabases 12345678)))
  (is (= 0 (core/bases-to-megabases 0)))
  (testing "missing values stay missing"
    (is (nil? (core/bases-to-megabases nil)))))


(deftest selected-runs-qc-test
  (let [db-state {:selected-run-ids ["R1"]
                  :library-qc {"R1" {"short" [{:library_id "A"}]
                                     "hybrid" [{:library_id "B"}]}
                               "R2" {"short" [{:library_id "C"}]}}}]
    (testing "only selected runs, across all analysis types"
      (is (= #{"A" "B"}
             (set (map :library_id (core/selected-runs-qc db-state :library-qc))))))
    (testing "nothing selected"
      (is (empty? (core/selected-runs-qc {} :library-qc))))))


(deftest qc-thresholds-test
  (testing "defaults fill in for thresholds the server didn't provide"
    (is (= {:min-megabases-short 75 :min-assembly-n50 10000}
           (core/qc-thresholds {:qc-thresholds {:min_megabases_short 75}})))))

(deftest data-shape-test
  (is (core/records? [{:a 1}]))
  (is (core/records? []))
  (is (not (core/records? {:a 1})))
  (is (not (core/records? ["x"])))
  (is (core/sequencing-runs? [{:run_id "R1"}]))
  (is (not (core/sequencing-runs? [{:id "R1"}]))))

(deftest no-rows-message-test
  (is (= "Select one or more runs to see QC results"
         (core/qc-no-rows-message {} "library QC")))
  (is (= "No plasmid QC for the selected runs"
         (core/qc-no-rows-message {:selected-run-ids ["R1"]} "plasmid QC")))
  (is (= "Sequencing runs couldn't be loaded (see the message above)"
         (core/runs-no-rows-message {:requests {"data/sequencing_runs.json" {:status :error}}}))))

(deftest unnest-records-test
  (testing "a list wrapped in a list is flattened one level"
    (is (= [{:a 1} {:a 2}] (core/unnest-records [[{:a 1} {:a 2}]]))))
  (testing "several inner lists are joined in order"
    (is (= [{:a 1} {:a 2} {:a 3}] (core/unnest-records [[{:a 1}] [{:a 2} {:a 3}]]))))
  (testing "already-flat and empty lists are unchanged"
    (is (= [{:a 1}] (core/unnest-records [{:a 1}])))
    (is (= [] (core/unnest-records []))))
  (testing "only one level is flattened, so deeper nesting still fails validation"
    (is (not (core/records? (core/unnest-records [[[{:a 1}]]])))))
  (testing "mixed lists and maps are left alone (and fail validation)"
    (is (not (core/records? (core/unnest-records [[{:a 1}] {:a 2}]))))))
