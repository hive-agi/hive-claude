(ns hive-claude.guard.hook-ledger-test
  "The generated hive-guard hook fails open, and every fail-open appends a
   `:guard/unjudged` line to the guard ledger so guard downtime can be counted.

   The hook's ledger code lives in `resources/hive_claude/guard/hook_ledger.bb`
   and is inlined into the dispatcher. These tests EVALUATE THAT SAME TEXT, so
   what is asserted is what the hook runs, not a copy of it."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-claude.guard.projection :as p]
            [hive-test.trifecta :refer [deftrifecta]]
            [cheshire.core :as json]
            [clojure.java.shell :as shell]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private hook-ns
  "The hook's ledger source, loaded into a namespace of its own with the same
   `io` and `str` aliases the dispatcher requires before inlining it."
  (let [n (create-ns 'hive-claude.guard.hook-ledger-under-test)]
    (binding [*ns* n]
      (refer-clojure)
      (alias 'io (find-ns 'clojure.java.io))
      (alias 'str (find-ns 'clojure.string))
      (load-string p/hook-ledger-source))
    n))

(defn- hook-fn [sym] @(ns-resolve hook-ns sym))

(defn- tmp-path []
  (str (System/getProperty "java.io.tmpdir")
       "/hook-ledger-test-" (System/nanoTime) "/guard-ledger.ednl"))

(defn- read-lines [path]
  (when (.exists (io/file path))
    (mapv edn/read-string (str/split-lines (slurp path)))))

(defn- cleanup! [path]
  (io/delete-file (io/file path) true)
  (io/delete-file (.getParentFile (io/file path)) true))

(defn appended-record
  "Append one fail-open for `{:reason :payload}` to a fresh ledger and answer
   `{:written? :lines}`, the lines read back as EDN. One argument, as a
   trifecta subject takes."
  [{:keys [reason payload]}]
  (let [path (tmp-path)]
    (try
      (let [ok? ((hook-fn 'append-unjudged!) path reason payload 42)]
        {:written? ok? :lines (read-lines path)})
      (finally (cleanup! path)))))

(deftrifecta fail-open-appends-one-unjudged-record
  hive-claude.guard.hook-ledger-test/appended-record
  {:golden-path "test/golden/guard/hook-unjudged-record.edn"
   :cases {:unreachable {:reason "7910: unreachable: Connection refused"
                         :payload {:tool_name "Bash" :hook_event_name "PreToolUse"}}
           :unreadable  {:reason "unreadable payload" :payload nil}
           :seam-gap    {:reason ":remote-threw boom" :payload {:tool_name "Edit"}}}
   :gen (gen/fmap (fn [[r t]] {:reason r :payload {:tool_name t}})
                  (gen/tuple (gen/not-empty gen/string-alphanumeric)
                             (gen/not-empty gen/string-alphanumeric)))
   :pred (fn [{:keys [written? lines]}]
           (and written?
                (= 1 (count lines))
                (= :guard/unjudged (:rule-id (first lines)))
                (= 42 (:at (first lines)))
                (string? (:reason (first lines)))))
   :num-tests 25
   :mutations [["writes-nothing" (fn [_] {:written? true :lines []})]
               ["wrong-rule-id" (fn [_] {:written? true
                                         :lines [{:rule-id :guard/deny :at 42 :reason "x"}]})]]})

(deftest the-record-names-reason-tool-and-time
  (let [r ((hook-fn 'unjudged-record) "nREPL down" {:tool_name "Bash" :hook_event_name "PreToolUse"} 99)]
    (is (= {:rule-id :guard/unjudged :reason "nREPL down" :tool "Bash"
            :event "PreToolUse" :at 99}
           r))))

(deftest an-unreadable-payload-still-records-without-a-tool
  (doseq [payload [nil "garbage" [] {}]]
    (let [r ((hook-fn 'unjudged-record) "unreadable payload" payload 1)]
      (is (= :guard/unjudged (:rule-id r)))
      (is (not (contains? r :tool)) (pr-str payload)))))

(deftest a-huge-reason-is-clipped
  (let [r ((hook-fn 'unjudged-record) (apply str (repeat 100000 "x")) {:tool_name "Bash"} 1)]
    (is (= 512 (count (:reason r))))))

(deftest records-accumulate-one-line-each
  (let [path (tmp-path)
        append! (hook-fn 'append-unjudged!)]
    (try
      (dotimes [i 3] (append! path (str "r" i) {:tool_name "Bash"} i))
      (is (= ["r0" "r1" "r2"] (mapv :reason (read-lines path))))
      (finally (cleanup! path)))))

(deftest an-unwritable-ledger-is-swallowed
  (testing "the path's parent is a regular file, so it can neither be made nor appended"
    (let [blocker (java.io.File/createTempFile "hook-ledger-blocker" ".txt")
          path    (str blocker "/sub/guard-ledger.ednl")]
      (try
        (is (false? ((hook-fn 'append-unjudged!) path "r" {:tool_name "Bash"} 1)))
        (is (false? ((hook-fn 'append-unjudged!) nil "r" {:tool_name "Bash"} 1))
            "even a nil path must not throw")
        (finally (.delete blocker))))))

(deftest the-ledger-path-honours-the-env-then-the-jvm-default
  (let [lp (hook-fn 'ledger-path)]
    (is (= "/x/ledger.ednl" (lp "/x/ledger.ednl" "/home/u")))
    (is (= "/home/u/.config/hive-mcp/guard-ledger.ednl" (lp nil "/home/u")))
    (is (= "/home/u/.config/hive-mcp/guard-ledger.ednl" (lp "  " "/home/u"))
        "a blank env value is no value")))

(deftest the-dispatcher-records-before-it-exits
  (let [script (p/dispatcher-script "one line")]
    (is (str/includes? script (str/trim p/hook-ledger-source))
        "the script inlines the very text these tests evaluate")
    (testing "every failure goes through open!, which records, then prints the REFUSAL and exits 0"
      (let [forms (read-string (str "[" (subs script (str/index-of script "(require")) "]"))
            open  (some (fn [f] (when (and (seq? f) (= 'defn (first f)) (= 'open! (second f))) f)) forms)
            text  (pr-str open)]
        (is (some? open))
        (is (str/includes? text "record-unjudged!"))
        (is (< (str/index-of text "record-unjudged!") (str/index-of text "System/exit"))
            "the record is appended before the process exits")
        (testing "FAIL CLOSED: it prints the refuse literal, never {}"
          (is (not (str/includes? text "\"{}\""))
              "printing {} is the bug: Claude Code reads it as no decision and runs the call")
          (is (str/includes? text "permissionDecision"))
          (is (str/includes? text "\\\"deny\\\"")))))
    (testing "a crash of the hook's own code refuses too"
      (is (str/includes? script "hook crashed")))))

(defn- bb-available?
  "True when babashka is on PATH (or BB_BIN). The CI composite action installs it
   only when a bb.edn exists, and this repo has none, so .github/workflows/pr.yml
   passes install-babashka: 'true'. Where bb is absent the hook-driving tests
   SKIP LOUDLY instead of erroring: visible, not red."
  []
  (try
    (zero? (:exit (shell/sh (or (System/getenv "BB_BIN") "bb") "--version")))
    (catch Throwable _ false)))

(def ^:private bb? (bb-available?))

(defmacro deftest-bb
  "A deftest whose body needs babashka on PATH (see `bb-available?`).

   Where bb is ABSENT the body does not run and the test asserts `true` with the
   reason in the message: kaocha counts a test with no assertion as a FAILURE, and
   a runner without babashka must be visible (the message) but not red. The real
   assertions run wherever bb exists — locally, and in CI once the pinned
   pr-ci action carries the install-babashka input (hive-build 376c0f9)."
  [nm & body]
  `(deftest ~nm
     (if bb?
       (do ~@body)
       (is true (str "SKIPPED " '~nm
                     ": no bb on PATH; .github/workflows/pr.yml sets"
                     " install-babashka: 'true'")))))

(defn- run-hook
  "Run the REAL generated hook as a babashka process with `payload` on stdin,
   `env` overlaid. Returns {:out :err :exit} with the two streams captured
   separately."
  [script-text payload env]
  (let [f (java.io.File/createTempFile "hive-guard-hook-" ".bb")]
    (.deleteOnExit f)
    (spit f script-text)
    (.setExecutable f true true)
    (let [pb (doto (ProcessBuilder. [(or (System/getenv "BB_BIN") "bb") (str f)]))]
      (doseq [[k v] env] (.put (.environment pb) k v))
      (let [proc  (.start pb)
            out-f (future (slurp (.getInputStream proc)))
            err-f (future (slurp (.getErrorStream proc)))]
        (with-open [w (java.io.OutputStreamWriter. (.getOutputStream proc))]
          (.write w (json/generate-string payload))
          (.flush w))
        (let [done (.waitFor proc 90 java.util.concurrent.TimeUnit/SECONDS)]
          {:out  (deref out-f 5000 "")
           :err  (deref err-f 5000 "")
           :exit (if done (.exitValue proc) ::timeout)})))))

(defn- dead-port
  "A loopback port nothing listens on."
  []
  (with-open [s (java.net.ServerSocket. 0 (int 1) (java.net.InetAddress/getLoopbackAddress))]
    (.getLocalPort s)))

(def ^:private hook-payload
  {:hook_event_name "PreToolUse" :tool_name "Bash"
   :tool_input {:command "ls"} :session_id "s-1" :cwd "/tmp"})

(deftest-bb the-real-hook-refuses-when-no-seam-answers
  ;; L1216-GUARD-SEAM-FAIL-CLOSED. The generated hook used to print {} here, and
  ;; Claude Code reads {} as "no decision" and RUNS the call.
  (let [script (p/dispatcher-script "Generated from 1 rule(s) covering PreToolUse.")
        ldg    (str (System/getProperty "java.io.tmpdir")
                    "/hive-guard-hook-ledger-" (System/nanoTime) ".ednl")
        {:keys [out err exit]} (run-hook script hook-payload
                                         {"HIVE_GUARD_NREPL_PORT" (str (dead-port))
                                          "HIVE_GUARD_LEDGER_PATH" ldg})]
    (try
      (testing "it REFUSES, in Claude Code's own shape, and never prints {}"
        (is (not= "{}" (str/trim out)) (str "the hook allowed the call unjudged: " out))
        (is (= "deny" (get-in (json/parse-string (str/trim out) true)
                              [:hookSpecificOutput :permissionDecision]))
            (str "out=" out))
        (is (str/includes? (get-in (json/parse-string (str/trim out) true)
                                   [:hookSpecificOutput :permissionDecisionReason])
                           "guard error, refused")))
      (testing "the reason is on stderr and the exit code is Claude's (0: it reads the JSON)"
        (is (str/includes? err "REFUSED"))
        (is (str/includes? err "unreachable"))
        (is (= 0 exit)))
      (testing "and the allow-because-unreachable is still recorded in the ledger"
        (is (str/includes? (slurp ldg) ":guard/unjudged"))
        (is (str/includes? (slurp ldg) "unreachable")))
      (finally
        (.delete (java.io.File. ^String ldg))))))

(deftest-bb the-real-hook-refuses-an-unreadable-payload
  (let [script (p/dispatcher-script "Generated from 1 rule(s) covering PreToolUse.")
        ldg    (str (System/getProperty "java.io.tmpdir")
                    "/hive-guard-hook-ledger2-" (System/nanoTime) ".ednl")
        {:keys [out err exit]} (run-hook script "not a payload map"
                                         {"HIVE_GUARD_NREPL_PORT" (str (dead-port))
                                          "HIVE_GUARD_LEDGER_PATH" ldg})]
    (try
      (is (= "deny" (get-in (json/parse-string (str/trim out) true)
                            [:hookSpecificOutput :permissionDecision]))
          (str "an unreadable payload used to open unjudged; out=" out))
      (is (str/includes? err "unreadable payload"))
      (is (= 0 exit))
      (finally (.delete (java.io.File. ^String ldg))))))

(deftest-bb a-hook-that-prints-empty-braces-would-fail-this-suite
  ;; The named mutation: the pre-fix printer. Render the hook with the refuser's
  ;; encoder answering {} (what the hook printed until 2026-12-16) and prove the
  ;; assertions in the-real-hook-refuses-when-no-seam-answers FAIL on those bytes.
  (let [broken (with-redefs [p/fail-closed-json (constantly "{}")]
                 (p/dispatcher-script "x"))
        ldg    (str (System/getProperty "java.io.tmpdir")
                    "/hive-guard-hook-ledger3-" (System/nanoTime) ".ednl")
        {:keys [out exit]} (run-hook broken hook-payload
                                     {"HIVE_GUARD_NREPL_PORT" (str (dead-port))
                                      "HIVE_GUARD_LEDGER_PATH" ldg})]
    (try
      (is (= "{}" (str/trim out)) "this mutant prints {} and is what the fail-closed assertions kill")
      (is (= 0 exit))
      (finally (.delete (java.io.File. ^String ldg))))))
