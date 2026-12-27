(ns hive-claude.headless.process-backend-test
  "The :claude-process backend: a clean exit keeps its result and reports
   :completed, a failed one reports :dead with its cause, and a spawn
   forwards its task id so the exit is journaled under it (HIVE-FB-3 item 3)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-claude.headless.process :as process]
            [hive-claude.headless.process-backend :as pb]
            [hive-spi.addon.headless :as headless]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn- backend!
  "The :claude-process backend with process/available? forced true."
  []
  (with-redefs [process/available? (constantly true)]
    (pb/make-claude-process-backend)))

(deftest spawn-passes-task-id-through-to-process-spawn
  (let [spawned (atom nil)
        backend (backend!)
        ctx {:id "ling-1" :cwd "/tmp"}
        opts {:task "do the thing" :task-id "task-1" :buffer-capacity 100}]
    (with-redefs [process/spawn-process! (fn [id o]
                                           (reset! spawned {:id id :opts o})
                                           {:pid 4242})]
      (is (= "ling-1" (headless/headless-spawn! backend ctx opts))))
    (is (= "ling-1" (:id @spawned)))
    (is (= "task-1" (get-in @spawned [:opts :task-id]))
        "the task id reaches process/spawn-process!, so the exit journals under it")
    (is (= "do the thing" (get-in @spawned [:opts :task])))))

(deftest a-clean-exit-reports-completed-not-dead
  (let [backend (backend!)]
    (with-redefs [process/process-status
                  (fn [_] {:ling-id "ling-1" :pid 42 :alive? false :exit-code 0
                           :exit-status :completed :exit-result "final answer"})]
      (let [st (headless/headless-status backend {:id "ling-1"} nil)]
        (is (= :completed (:slave/status st)))
        (is (false? (:headless-alive? st)))
        (is (= :completed (:headless-exit-status st)))
        (testing "with a ds-status the verdict is carried too"
          (let [st2 (headless/headless-status backend {:id "ling-1"} {:slave/status :working})]
            (is (= :completed (:headless-exit-status st2)))
            (is (nil? (:headless-exit-cause st2)))))))))

(deftest a-failed-exit-reports-dead-with-its-cause
  (let [backend (backend!)]
    (with-redefs [process/process-status
                  (fn [_] {:ling-id "ling-1" :pid 42 :alive? false :exit-code 7
                           :exit-status :dead :exit-cause "fatal: model unavailable"})]
      (let [st (headless/headless-status backend {:id "ling-1"} nil)]
        (is (= :dead (:slave/status st)))
        (is (= :dead (:headless-exit-status st)))
        (is (= "fatal: model unavailable" (:headless-exit-cause st)))))))

(deftest a-live-process-still-reads-idle
  (let [backend (backend!)]
    (with-redefs [process/process-status
                  (fn [_] {:ling-id "ling-1" :pid 42 :alive? true})]
      (let [st (headless/headless-status backend {:id "ling-1"} nil)]
        (is (= :idle (:slave/status st)))
        (is (true? (:headless-alive? st)))))))
