(ns hive-claude.guard.projection-test
  "Contract tests for the :claude-code IGuardProjection.

   Three properties carry this namespace:

   1. Every hook event the projection CLAIMS to map decodes into a conformant
      GuardEvent, and an event it does not map answers nil rather than guessing.
   2. The guard can REFUSE but never PERMIT. `permissionDecision` appears on a
      deny and on nothing else, so no verdict this projection encodes can widen
      a permission the user's own rules were going to be asked about.
   3. `render-config` is pure and rule-derived: it writes nothing, its hook
      registrations follow the phases the rule set carries, and the script it
      emits contains no rule."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-claude.guard.projection :as p]
            [hive-spi.guard.event :as ge]
            [hive-spi.guard.ports :as gp]
            [hive-spi.guard.rule :as gr]
            [cheshire.core :as json]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def ^:private proj (p/make-projection))

(def ^:private rule-set
  [(gr/guard-rule {:rule/id      :t/deny-sed
                   :rule/phases  #{:pre-tool}
                   :rule/match   {:match/tool ["Bash"]}
                   :rule/verdict :deny
                   :rule/reason  "structural edits go through carto"})
   (gr/guard-rule {:rule/id      :t/session-reminder
                   :rule/phases  #{:session-start :subagent-start}
                   :rule/match   {}
                   :rule/verdict :warn
                   :rule/reason  "carto is the interface"})])

;;; ===========================================================================
;;; Ling identity — headless lings are claude CLI processes behind this hook
;;; ===========================================================================

(def ^:private bash-pre
  {:hook_event_name "PreToolUse" :tool_name "Bash" :tool_input {:command "sleep 30"}})

(deftest a-ling-identity-the-hook-stamped-is-decoded
  (let [e (p/->event (assoc bash-pre :hive_ling {:slave_id "kb-triage-a2"
                                                 :depth "1"
                                                 :credential true}))]
    (is (ge/valid? e))
    (is (= "kb-triage-a2" (:agent/id e)))
    (is (= 1 (:ling/depth e)))
    (is (true? (:ling/credential? e)))))

(deftest a-coordinator-payload-carries-no-ling-identity
  (doseq [raw [bash-pre
               (assoc bash-pre :hive_ling {})
               (assoc bash-pre :hive_ling {:slave_id "" :depth "" :credential false})
               (assoc bash-pre :hive_ling "garbage")
               (assoc bash-pre :hive_ling {:depth "not-a-number"})]]
    (let [e (p/->event raw)]
      (is (ge/valid? e) (pr-str raw))
      (is (not-any? #(contains? e %) [:agent/id :ling/depth :ling/credential?]) (pr-str raw)))))

(deftest a-subagent-agent-id-is-decoded-as-its-own-context
  (let [e (p/->event (assoc bash-pre :session_id "s-1" :agent_id "a-77"))]
    (is (ge/valid? e))
    (is (= "s-1" (:session/id e)))
    (is (= "a-77" (:subagent/id e)))
    (is (not (contains? e :agent/id)) "a native subagent is not a ling"))
  (doseq [raw [(assoc bash-pre :session_id "s-1")
               (assoc bash-pre :session_id "s-1" :agent_id "")
               (assoc bash-pre :session_id "s-1" :agent_id 7)]]
    (is (not (contains? (p/->event raw) :subagent/id)) (pr-str raw))))

(deftest the-hook-reads-the-ling-identity-from-its-environment
  (let [s (p/dispatcher-script "one line")]
    (doseq [v ["CLAUDE_SWARM_SLAVE_ID" "HIVE_LING_DEPTH"]]
      (is (str/includes? s (str "(System/getenv \"" v "\")")) v))
    (is (str/includes? s ":hive_ling"))
    (testing "the credential's VALUE never leaves the process: only its presence"
      (is (str/includes? s "(some? (System/getenv \"HIVE_AGENT_CREDENTIAL\"))"))
      (is (= 1 (count (re-seq #"HIVE_AGENT_CREDENTIAL" s)))))))

(deftest the-hook-ignores-the-working-directory-bb-edn
  (testing "the shebang pins bb's config, so a project bb.edn in the session cwd
            cannot merge its :deps into the hook's add-deps (2026-10-06:
            Coord of unknown type from clones-ref/datahike)"
    (let [s (p/dispatcher-script "one line")]
      (is (str/starts-with? s "#!/usr/bin/env -S bb --config /dev/null\n"))
      (is (= 1 (count (filter #(str/starts-with? % "#!") (str/split-lines s))))))))

;;; ===========================================================================
;;; Identity
;;; ===========================================================================

(deftest the-projection-names-its-harness
  (is (= :claude-code (gp/harness-id proj)))
  (is (= :claude-code p/harness)
      "the id it registers under and the harness it stamps are one value"))

;;; ===========================================================================
;;; Decode
;;; ===========================================================================

(deftest every-mapped-hook-event-decodes-to-a-conformant-event
  (doseq [[raw expected-phase]
          [[{:hook_event_name "PreToolUse" :tool_name "Bash"
             :tool_input {:command "git add -A"} :cwd "/x" :session_id "s1"} :pre-tool]
           [{:hook_event_name "PostToolUse" :tool_name "Bash"
             :tool_input {:command "ls"} :tool_response "ok"} :post-tool]
           [{:hook_event_name "SessionStart" :source "startup"} :session-start]
           [{:hook_event_name "SubagentStart" :agent_type "Explore"} :subagent-start]
           [{:hook_event_name "UserPromptSubmit" :prompt "hi"} :prompt-submit]
           [{:hook_event_name "Stop"} :stop]]]
    (let [e (gp/decode-event proj raw)]
      (is (ge/valid? e) (str "not a conformant GuardEvent: " (pr-str raw)))
      (is (= expected-phase (:guard/phase e)))
      (is (= :claude-code (:guard/harness e))))))

(deftest the-decoded-event-carries-what-the-payload-carried
  (let [e (gp/decode-event proj {:hook_event_name "PreToolUse"
                                 :tool_name "Bash"
                                 :tool_input {:command "git add -A"}
                                 :tool_use_id "toolu_01"
                                 :cwd "/repo" :session_id "s1"})]
    (is (= "Bash" (:tool/name e)))
    (is (= {:command "git add -A"} (:tool/input e)))
    (is (= "/repo" (:cwd e)))
    (is (= "s1" (:session/id e)))
    (is (= "toolu_01" (:tool/use-id e))))
  (testing "a PostToolUse carries the same call's tool-use id"
    (let [e (gp/decode-event proj {:hook_event_name "PostToolUse" :tool_name "Bash"
                                   :tool_input {:command "ls"} :tool_response "ok"
                                   :tool_use_id "toolu_01" :session_id "s1"})]
      (is (= :post-tool (:guard/phase e)))
      (is (= "toolu_01" (:tool/use-id e)))
      (is (ge/valid? e))))
  (testing "a blank tool-use id is dropped, never guessed"
    (is (not (contains? (gp/decode-event proj {:hook_event_name "PreToolUse" :tool_name "Bash"
                                               :tool_use_id "  "})
                        :tool/use-id)))))

(deftest an-unmapped-hook-event-is-nil-not-a-guess
  (doseq [raw [{:hook_event_name "PreCompact"}
               {:hook_event_name "Notification"}
               {:hook_event_name "SubagentStop"}
               {:no-event-name true}]]
    (is (nil? (gp/decode-event proj raw))
        (str "a moment this projection does not map must decode to nil: " (pr-str raw))))
  (is (nil? (gp/decode-event proj "not-a-map"))))

(deftest a-tool-hook-without-a-tool-name-is-LOUD
  (doseq [raw [{:hook_event_name "PreToolUse" :tool_input {:command "x"}}
               {:hook_event_name "PostToolUse" :tool_name "  "}]]
    (let [ex (try (gp/decode-event proj raw) (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex)
          (str "expected a throw for " (pr-str raw)))
      (is (= :guard/undecodable-event (:error (ex-data ex)))
          "decoding half an event and judging on the missing half is the failure to avoid"))))

;;; ===========================================================================
;;; Encode — the guard refuses; it never permits
;;; ===========================================================================

(deftest a-deny-spends-the-permission-channel-and-says-why
  (let [out (gp/encode-decision proj {:guard/phase :pre-tool
                                      :guard/verdict :deny
                                      :guard/reason "stage explicit paths"
                                      :guard/rule-id :guard/no-git-add-all
                                      :guard/citations ["20260711024017-553c8d7b"]})
        h   (:hookSpecificOutput out)]
    (is (= "PreToolUse" (:hookEventName h)))
    (is (= "deny" (:permissionDecision h)))
    (is (str/includes? (:permissionDecisionReason h) "stage explicit paths"))
    (is (str/includes? (:permissionDecisionReason h) "20260711024017-553c8d7b")
        "a refusal names the entry that justifies it, or it cannot be argued with")
    (is (str/includes? (:permissionDecisionReason h) "no-git-add-all"))))

(deftest a-warn-advises-and-does-NOT-touch-the-permission-channel
  (let [h (:hookSpecificOutput
           (gp/encode-decision proj {:guard/phase :pre-tool
                                     :guard/verdict :warn
                                     :guard/reason "prefer carto search"
                                     :guard/rule-id :guard/carto-first-shell-search}))]
    (is (str/includes? (:additionalContext h) "prefer carto search"))
    (is (not (contains? h :permissionDecision))
        "writing \"allow\" here would AUTO-APPROVE a call the user's own rules were going to gate")))

(deftest an-ask-hands-the-call-to-the-operator-and-says-why
  (let [h (:hookSpecificOutput
           (gp/encode-decision proj {:guard/phase :pre-tool
                                     :guard/verdict :ask
                                     :guard/reason "this call reaches another project"
                                     :guard/rule-id :guard/session-project-scope
                                     :guard/citations ["20261015110032-298a2056"]}))]
    (is (= "PreToolUse" (:hookEventName h)))
    (is (= "ask" (:permissionDecision h)))
    (is (str/includes? (:permissionDecisionReason h) "asks you"))
    (is (str/includes? (:permissionDecisionReason h) "another project"))
    (is (str/includes? (:permissionDecisionReason h) "20261015110032-298a2056"))))

(deftest the-first-line-of-an-ask-names-the-rule-and-the-project
  (let [headline (fn [decision]
                   (-> (gp/encode-decision proj (merge {:guard/phase :pre-tool
                                                        :guard/verdict :ask
                                                        :guard/reason "why"}
                                                       decision))
                       (get-in [:hookSpecificOutput :permissionDecisionReason])
                       str/split-lines
                       first))]
    (is (= "The hive guard asks you before this call runs: rule :guard/session-project-scope, project baston, hive."
           (headline {:guard/rule-id :guard/session-project-scope
                      :guard/projects ["baston" "hive"]})))
    (is (= "The hive guard asks you before this call runs: rule :guard/x."
           (headline {:guard/rule-id :guard/x})))
    (is (= "The hive guard asks you before this call runs."
           (headline {})))))

(deftest an-ask-with-no-phase-still-asks-at-pre-tool
  (is (= "ask" (get-in (gp/encode-decision proj {:guard/verdict :ask :guard/reason "r"})
                       [:hookSpecificOutput :permissionDecision]))))

(deftest a-stop-cannot-prompt-so-an-ask-blocks
  (let [out (gp/encode-decision proj {:guard/phase :stop :guard/verdict :ask :guard/reason "r"})]
    (is (= "block" (:decision out)))
    (is (not (contains? out :hookSpecificOutput)))))

(deftest an-allow-is-silence
  (is (= {} (gp/encode-decision proj {:guard/phase :pre-tool :guard/verdict :allow}))))

(deftest no-verdict-can-widen-a-permission
  (testing "across every verdict, the only permissionDecisions this projection emits are deny and ask"
    (doseq [verdict [:allow :warn :ask :deny]]
      (let [h (:hookSpecificOutput
               (gp/encode-decision proj {:guard/phase :pre-tool
                                         :guard/verdict verdict
                                         :guard/reason "r"}))]
        (is (contains? #{nil "deny" "ask"} (:permissionDecision h))
            (str "verdict " verdict " emitted permissionDecision "
                 (pr-str (:permissionDecision h))))))))

;;; ===========================================================================
;;; Render
;;; ===========================================================================

(deftest render-config-defaults-to-the-home-hook-path
  (is (= "~/.claude/hooks/hive-guard.bb"
         (-> (gp/render-config proj rule-set) :files first :path))
      "with no injected path the projection targets the user's hook directory"))

(deftest render-config-writes-nothing-and-returns-content
  ;; Hermetic: the dispatcher path is INJECTED into a fresh temp dir, so the
  ;; assertion never reads the real ~/.claude, where an installed guard lives.
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory
                       "hive-guard-render" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (str (java.io.File. dir "hive-guard.bb"))
        proj (p/make-projection {:dispatcher-path path})
        {:keys [files settings-block notes]} (gp/render-config proj rule-set)
        script (:content (first files))]
    (try
      (is (= 1 (count files)) "one dispatcher, because the payload names its own moment")
      (is (= path (:path (first files))) "the injected path is the one rendered")
      (is (= #{path} (set (for [[_ ms] (:hooks settings-block) m ms h (:hooks m)] (:command h))))
          "every hook registration points at the same injected path")
      (is (= "0755" (:mode (first files))))
      (is (string? script))
      (is (seq notes))
      (is (map? settings-block))
      (is (empty? (.list dir)) "render-config must not have installed anything")
      (finally (.delete dir)))))

(deftest the-hook-registrations-follow-the-RULE-SET
  (let [events (-> (gp/render-config proj rule-set) :settings-block :hooks keys set)]
    (is (= #{"PreToolUse" "SessionStart" "SubagentStart"} events)
        "exactly the phases the rules carry — no more, no less")
    (is (not (contains? events "Stop"))
        "a rule set with no :stop rule registers no Stop hook"))
  (testing "an empty rule set registers no hooks at all"
    (is (empty? (-> (gp/render-config proj []) :settings-block :hooks))))
  (testing "a rule that ASKS at :pre-tool also registers PostToolUse, where the yes is seen"
    (let [asking (conj rule-set
                       (gr/guard-rule {:rule/id      :t/ask-foreign
                                       :rule/phases  #{:pre-tool}
                                       :rule/match   {:match/tool ["Bash"]}
                                       :rule/verdict :ask
                                       :rule/reason  "another project"}))
          hooks  (-> (gp/render-config proj asking) :settings-block :hooks)]
      (is (contains? (set (keys hooks)) "PostToolUse"))
      (is (= [{:matcher "*" :hooks [{:type "command" :command "~/.claude/hooks/hive-guard.bb" :timeout 10}]}]
             (get hooks "PostToolUse"))))))

(deftest the-generated-script-carries-no-rules
  (let [script (-> (gp/render-config proj rule-set) :files first :content)]
    (is (not (str/includes? script "carto is the interface"))
        "a reason baked into the script would be the second copy this epic exists to delete")
    (is (not (str/includes? script ":t/deny-sed")))
    (is (str/includes? script ":guard/decide")
        "it forwards to the one evaluator instead")
    (is (str/includes? script "GENERATED"))
    (is (str/includes? script "System/exit 0")
        "a guard that cannot answer must fail open rather than hold the tool call")))

(deftest the-generated-script-asks-the-coordinator-never-the-working-directory
  ;; 2026-09-29: bb-mcp's port resolver reads a .nrepl-port in the working
  ;; directory first. A session that spawned a project REPL left one behind, every
  ;; hook went to a REPL with no :guard/decide seam, answered :seam-absent, and
  ;; was allowed unjudged, so every deny rule was off for that session.
  (let [script (-> (gp/render-config proj rule-set) :files first :content)
        forms  (read-string (str "[" (subs script (str/index-of script "(require")) "]"))
        defs   (into {} (keep (fn [f] (when (and (seq? f) (= 'defn (first f)))
                                        [(second f) f])))
                     forms)]
    (is (not (str/includes? script "get-nrepl-port"))
        "the cwd-first resolver is the one that disarmed the guard")
    (is (contains? defs 'candidate-ports))
    (is (str/includes? (pr-str (defs 'candidate-ports)) "HIVE_GUARD_NREPL_PORT"))
    (is (str/includes? (pr-str (defs 'candidate-ports)) "\"7910\"")
        "the coordinator's own port is always a candidate")
    (is (str/includes? (pr-str (defs 'ask)) ":seam-absent")
        "a port with no seam is a miss that moves on, not an answer")))

(deftest the-script-holds-no-second-encoder
  (let [script  (-> (gp/render-config proj rule-set) :files first :content)
        refusal (p/fail-closed-json)]
    (testing "the script's ONE refuse literal is the projection's own encoder output,
              decided at render time"
      (is (str/includes? script (pr-str refusal))
          "the literal IS fail-closed-json: ->hook-output of the fail-closed
           decision, so the script carries a literal and no encoder")
      (is (= "deny" (get-in (json/parse-string refusal true)
                            [:hookSpecificOutput :permissionDecision])))
      (testing "and nothing else in the script derives a permissionDecision"
        (is (= 2 (count (re-seq #"permissionDecision" script)))
            "key + Reason inside the ONE refuse literal; a second encoder is the copy that rots")
        (is (not (str/includes? script "(case (:guard/verdict")))))
    (testing "it still forwards what the seam encoded"
      (is (str/includes? script "hookSpecificOutput"))
      (is (str/includes? script "select-keys dec [:hookSpecificOutput :decision :reason :systemMessage]")))))

(deftest a-decision-carrying-no-phase-still-refuses
  (testing ":pre-tool is the only DENIABLE phase, so a deny resolves its hook event
            from the vocabulary rather than needing to be told"
    (let [h (:hookSpecificOutput (gp/encode-decision proj {:guard/verdict :deny
                                                           :guard/reason "no"}))]
      (is (= "PreToolUse" (:hookEventName h)))
      (is (= "deny" (:permissionDecision h)))))
  (testing "a warn with no phase is silence, not a malformed hook output"
    (is (= {} (gp/encode-decision proj {:guard/verdict :warn :guard/reason "hm"})))))

(deftest no-encoded-output-ever-carries-a-nil-hook-event
  (doseq [d [{:guard/verdict :deny :guard/reason "r"}
             {:guard/verdict :warn :guard/reason "r"}
             {:guard/verdict :allow}
             {:guard/phase :pre-tool :guard/verdict :deny :guard/reason "r"}
             {:guard/phase :session-start :guard/verdict :warn :guard/reason "r"}
             {:guard/phase :stop :guard/verdict :warn :guard/reason "r"}]]
    (let [out (gp/encode-decision proj d)]
      (when-let [h (:hookSpecificOutput out)]
        (is (string? (:hookEventName h))
            (str "a hook output naming no event is malformed: " (pr-str d)))))))

(deftest the-provenance-header-says-what-it-was-generated-from
  (let [script (-> (gp/render-config proj rule-set) :files first :content)]
    (is (str/includes? script "2 rule(s)"))
    (is (str/includes? script "PreToolUse"))))

(deftest a-provenance-that-would-corrupt-the-script-is-refused
  (testing "a newline ends the ;; comment and leaves the rest as code"
    (let [ex (try (p/dispatcher-script "line one\n(System/exit 1)")
                  (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :guard/invalid-provenance (:error (ex-data ex))))))
  (testing "and the rule SET is not a provenance, however plausible it looks"
    ;; Passing rule-set here would inline every rule into the header of a file
    ;; whose next line says it carries none — the copy that rots.
    (let [ex (try (p/dispatcher-script rule-set) (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :guard/invalid-provenance (:error (ex-data ex))))))
  (testing "a one-line summary is accepted and lands in the header"
    (let [script (p/dispatcher-script "Generated from 2 rule(s).")]
      (is (str/includes? script ";; Generated from 2 rule(s)."))
      (is (str/includes? script "carries NO rules")))))

(deftest every-line-of-the-header-is-a-comment
  (testing "nothing above the first form can be read as code"
    (let [script (-> (gp/render-config proj rule-set) :files first :content)
          header (take-while #(not (str/starts-with? % "(")) (str/split-lines script))]
      (doseq [line header]
        (is (or (str/blank? line)
                (str/starts-with? line ";;")
                (str/starts-with? line "#!"))
            (str "header line is not a comment: " (pr-str line)))))))

(deftest a-stop-deny-blocks-the-turn-through-the-top-level-channel
  (testing "Claude Code reads a Stop hook's top-level decision, not hookSpecificOutput"
    (let [out (p/->hook-output {:guard/verdict :deny :guard/phase :stop
                                :guard/reason "merge your branch"
                                :guard/rule-id :guard/x})]
      (is (= "block" (:decision out)))
      (is (str/includes? (:reason out) "merge your branch"))
      (is (not (contains? out :hookSpecificOutput)))
      (is (not (str/includes? (pr-str out) "permissionDecision"))
          "a Stop block never touches the permission channel")))
  (testing "a Stop warn is a user-visible systemMessage; an allow is silence"
    (is (string? (:systemMessage (p/->hook-output {:guard/verdict :warn :guard/phase :stop
                                                   :guard/reason "heads up"}))))
    (is (= {} (p/->hook-output {:guard/verdict :allow :guard/phase :stop}))))
  (testing "the dispatcher forwards the Stop keys"
    (is (str/includes? (p/dispatcher-script "one line") ":decision :reason"))))

(deftest stop-decodes-the-transcript-path-and-the-reentry-mark
  (let [ev (gp/decode-event proj {:hook_event_name "Stop" :session_id "s1"
                                  :transcript_path "/home/u/.claude/projects/p/s1.jsonl"
                                  :stop_hook_active true})]
    (is (ge/valid? ev))
    (is (= "/home/u/.claude/projects/p/s1.jsonl" (:transcript/path ev))
        "a :stop enricher reads the ending turn from here")
    (is (true? (:stop/hook-active? ev))
        "a re-entry after a block is marked, so no rule holds the turn twice"))
  (testing "a first Stop carries no re-entry mark, and malformed values are dropped"
    (let [ev (gp/decode-event proj {:hook_event_name "Stop" :session_id "s1"
                                    :transcript_path "  " :stop_hook_active false})]
      (is (ge/valid? ev))
      (is (not (contains? ev :transcript/path)))
      (is (not (contains? ev :stop/hook-active?))))))
