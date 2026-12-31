(ns hive-claude.guard.projection
  "ClaudeProjection — the `IGuardProjection` for Claude Code's hook system.

   `harness-id` is :claude-code.

   RAW SHAPE. A parsed Claude Code hook payload, keywordized:

     {:hook_event_name \"PreToolUse\"   the moment; maps onto :guard/phase
      :tool_name       string          present at the tool phases
      :tool_input      map             the tool's arguments
      :tool_response   any             :post-tool only
      :prompt          string          :prompt-submit only
      :source          string          :session-start trigger
      :agent_type      string          :subagent-start only
      :session_id      string
      :cwd             string}

   decode-event
     Returns a `:guard/harness :claude-code` GuardEvent, or nil for a hook event
     this projection does not map. Throws ex-info {:error
     :guard/undecodable-event} when the payload IS a mapped moment but cannot be
     read.

   encode-decision
     Claude Code's `hookSpecificOutput` map.

     A deny is the only verdict that spends the `permissionDecision` channel.
     An allow encodes to `{}` and a warn to `additionalContext` ALONE, with no
     `permissionDecision` — writing \"allow\" there would auto-approve a call the
     user's own permission rules were going to be asked about, so the guard
     would be GRANTING permission while reporting that it merely allowed. The
     guard's job is to refuse, never to permit.

   render-config
     The dispatcher script and the settings.json hook block, as content. Writes
     nothing.

     The generated hook carries NO RULES. It is transport: it forwards the raw
     payload to the live `:guard/decide` seam and writes back what that answers.
     The rule set shapes only WHICH hook events are registered — a rule set with
     no :stop rule registers no Stop hook — and the provenance header. That is
     the whole point: one evaluator, so an edit to the memory entry that states
     a rule changes what fires without anything being regenerated."
  (:require [clojure.string :as str]
            [hive-spi.guard.event :as ge]
            [hive-spi.guard.ports :as gp]
            [clojure.java.io :as io]
            [cheshire.core :as json]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(def harness
  "The `:guard/harness` this projection stamps, and the id it registers under."
  :claude-code)

(def event->phase
  "Claude Code hook event names, mapped onto guard phases.

   An event absent from this map is one the guard does not judge; `decode-event`
   answers nil for it rather than guessing a phase."
  {"PreToolUse"       :pre-tool
   "PostToolUse"      :post-tool
   "SessionStart"     :session-start
   "SubagentStart"    :subagent-start
   "UserPromptSubmit" :prompt-submit
   "Stop"             :stop})

(def phase->event
  "The inverse of `event->phase`, for rendering the hook registrations."
  (into {} (map (fn [[e p]] [p e])) event->phase))

(def ^:private trigger-keys
  "SessionStart `source` values, as phase triggers."
  {"startup" :startup "resume" :resume "clear" :clear "compact" :compact})

;;; ===========================================================================
;;; Decode — Claude Code payload -> GuardEvent
;;; ===========================================================================

(defn- optional-entries
  "The common GuardEvent entries `raw` actually carries. A subagent's
   `agent_id` becomes `:subagent/id`, so a subagent sharing its parent's
   `session_id` is still its own context (hive-guard.core.advisory)."
  [{:keys [session_id cwd agent_id]}]
  (cond-> {}
    (not (str/blank? session_id)) (assoc :session/id session_id)
    (not (str/blank? cwd))        (assoc :cwd cwd)
    (and (string? agent_id) (not (str/blank? agent_id)))
    (assoc :subagent/id agent_id)))

(defn- ->depth
  "A ling depth from the hook's string (or number), or nil."
  [v]
  (cond
    (integer? v) (long v)
    (string? v)  (try (Long/parseLong (str/trim v)) (catch Exception _ nil))
    :else        nil))

(defn- ling-entries
  "The ling identity the dispatcher stamped under `:hive_ling`, read from the
   hook process's environment. Claude Code's own payload carries none, and a
   headless ling IS a `claude` process behind this same hook, so without these
   a ling's call is indistinguishable from the operator's.

     :slave_id   CLAUDE_SWARM_SLAVE_ID  -> :agent/id
     :depth      HIVE_LING_DEPTH        -> :ling/depth (long)
     :credential HIVE_AGENT_CREDENTIAL present -> :ling/credential? true

   Only the credential's PRESENCE crosses: its value never leaves the hook.
   Anything malformed is dropped, never guessed. Pure."
  [{:keys [hive_ling]}]
  (if-not (map? hive_ling)
    {}
    (let [{:keys [slave_id depth credential]} hive_ling
          d (->depth depth)]
      (cond-> {}
        (and (string? slave_id) (not (str/blank? slave_id))) (assoc :agent/id slave_id)
        d                   (assoc :ling/depth d)
        (true? credential)  (assoc :ling/credential? true)))))

(defn- stop-entries
  "The Stop payload's turn facts: `transcript_path` -> `:transcript/path` (where
   a :stop enricher reads the ending turn), `stop_hook_active` ->
   `:stop/hook-active?` (this Stop is a re-entry after a block, so a rule must
   not hold the turn again). The turn's text and tool calls are read from the
   transcript, never from a payload summary: only the transcript shows whether
   the turn raised an ask. Malformed values are dropped. Pure."
  [{:keys [transcript_path stop_hook_active]}]
  (cond-> {}
    (and (string? transcript_path) (not (str/blank? transcript_path)))
    (assoc :transcript/path transcript_path)
    (true? stop_hook_active) (assoc :stop/hook-active? true)))

(defn- phase-entries
  "The phase-specific GuardEvent entries for `phase` out of `raw`. At the
   tool phases, Claude Code's `tool_use_id` becomes `:tool/use-id`: the one
   id a PreToolUse and the PostToolUse of the SAME call share, which is how
   the guard learns a call it prompted for was allowed (it ran)."
  [phase {:keys [tool_name tool_input tool_response prompt source agent_type tool_use_id] :as raw}]
  (let [use-id (when (and (string? tool_use_id) (not (str/blank? tool_use_id))) tool_use_id)]
    (case phase
      :pre-tool       (cond-> {:tool/name tool_name}
                        (map? tool_input) (assoc :tool/input tool_input)
                        use-id            (assoc :tool/use-id use-id))
      :post-tool      (cond-> {:tool/name tool_name}
                        (map? tool_input)     (assoc :tool/input tool_input)
                        (some? tool_response) (assoc :tool/result tool_response)
                        use-id                (assoc :tool/use-id use-id))
      :session-start  (cond-> {}
                        (trigger-keys source) (assoc :session/trigger (trigger-keys source)))
      :subagent-start (cond-> {}
                        (string? agent_type) (assoc :agent/type agent_type))
      :prompt-submit  {:prompt (or prompt "")}
      :stop           (stop-entries raw))))

(defn ->event
  "Assemble the GuardEvent `raw` describes, or nil when it describes none.
   The decode half, exposed for a caller that already holds the parsed payload.
   A `:hive_ling` map the dispatcher stamped becomes the ling identity
   (`ling-entries`)."
  [raw]
  (when (map? raw)
    (when-let [phase (event->phase (:hook_event_name raw))]
      (when (and (ge/tool-phase? phase) (str/blank? (:tool_name raw)))
        (throw (ex-info "guard: a Claude Code tool hook carries no tool_name"
                        {:error :guard/undecodable-event :raw raw})))
      (try
        (ge/guard-event (merge {:guard/phase phase :guard/harness harness}
                               (optional-entries raw)
                               (ling-entries raw)
                               (phase-entries phase raw)))
        (catch Exception e
          (throw (ex-info "guard: could not decode a Claude Code hook payload"
                          {:error :guard/undecodable-event :raw raw} e)))))))

;;; ===========================================================================
;;; Encode — GuardDecision -> hookSpecificOutput
;;; ===========================================================================

(defn- refusal-text
  "The body Claude Code shows for a refused call."
  [{:guard/keys [reason rule-id citations]}]
  (str "REFUSED by the hive guard.\n\n" reason
       (when (seq citations)
         (str "\n\nStated by: " (str/join ", " citations)))
       (when rule-id (str "\nRule: " rule-id))))

(defn- advisory-text
  "The body Claude Code shows as additional context for an advisory."
  [{:guard/keys [reason rule-id]}]
  (str "GUARD — " reason (when rule-id (str " [" rule-id "]"))))

(defn- ask-headline
  "The first line of an ask: which rule asks, and about which project. A
   terminal prompt can cut everything after it."
  [{:guard/keys [rule-id projects]}]
  (let [about (cond-> []
                rule-id        (conj (str "rule " rule-id))
                (seq projects) (conj (str "project " (str/join ", " projects))))]
    (str "The hive guard asks you before this call runs"
         (when (seq about) (str ": " (str/join ", " about)))
         ".")))

(defn- ask-text
  "The body Claude Code shows the operator when the guard asks for permission."
  [{:guard/keys [reason rule-id citations] :as decision}]
  (str (ask-headline decision) "\n\n" reason
       (when (seq citations)
         (str "\n\nStated by: " (str/join ", " citations)))
       (when rule-id (str "\nRule: " rule-id))))

(defn- hook-event-for
  "The Claude Code hook event a decision applies to.

   Normally the phase the guard stamped onto the decision. A `:deny` or `:ask`
   with no phase still resolves, because `:pre-tool` is the only DENIABLE phase — that
   is read off the event vocabulary, not guessed. A `:warn` with no phase
   resolves to nil and encodes to silence: a lost advisory costs a line of
   context, where a lost refusal would cost the refusal."
  [decision]
  (or (phase->event (:guard/phase decision))
      (when (contains? #{:deny :ask} (:guard/verdict decision)) "PreToolUse")))

(defn- block-text
  "The reason Claude Code hands the model when a Stop is blocked."
  [{:guard/keys [reason rule-id citations]}]
  (str "NOT DONE — the hive guard blocked ending this turn.\n\n" reason
       (when (seq citations)
         (str "\n\nStated by: " (str/join ", " citations)))
       (when rule-id (str "\nRule: " rule-id))))

(defn ->hook-output
  "Claude Code's hook output for `decision`.

   `:deny`  -> permissionDecision \"deny\" + the reason.
   `:ask`   -> permissionDecision \"ask\" + the reason: Claude Code prompts the
               operator, and the call runs only on their yes.
   `:warn`  -> additionalContext only; the call proceeds under the user's own
               permission rules, untouched.
   `:allow` -> {} — silence, so nothing the guard says can widen a permission.

   Stop is the exception to the hookSpecificOutput channel: Claude Code reads a
   Stop hook's TOP-LEVEL `decision`/`reason`. A `:deny` at :stop encodes to
   `{:decision \"block\"}` — the turn does not end, and the model is handed the
   reason to act on. A Stop cannot prompt, so an `:ask` there blocks the same
   way. A `:warn` at :stop encodes to `systemMessage`, shown to
   the user, since a Stop has no model-context channel.
   Pure; never throws."
  [decision]
  (if-let [hook-event (hook-event-for decision)]
    (if (= "Stop" hook-event)
      (case (:guard/verdict decision)
        :deny {:decision "block" :reason (block-text decision)}
        :ask  {:decision "block" :reason (block-text decision)}
        :warn {:systemMessage (advisory-text decision)}
        {})
      (let [base {:hookEventName hook-event}]
        (case (:guard/verdict decision)
          :deny {:hookSpecificOutput
                 (assoc base :permissionDecision "deny"
                        :permissionDecisionReason (refusal-text decision))}
          :ask  {:hookSpecificOutput
                 (assoc base :permissionDecision "ask"
                        :permissionDecisionReason (ask-text decision))}
          :warn {:hookSpecificOutput
                 (assoc base :additionalContext (advisory-text decision))}
          {})))
    {}))

;;; ===========================================================================
;;; Render — the dispatcher and the settings block
;;; ===========================================================================

(def ^:private transport-coord
  "The pinned coordinate the generated hook resolves for its nREPL client.

   PINNED, never RELEASE: a hook that resolves the newest artifact on every
   invocation can change what gates a session without anyone editing anything."
  "io.github.hive-agi/bb-mcp {:mvn/version \"1.2.14\"}")

(def hook-ledger-source
  "The bb source the dispatcher inlines to record an allow-because-unreachable.

   Kept as a resource, not as an escaped string inside `dispatcher-script`, so
   the very text the hook runs is what a test evaluates. It defines
   `ledger-path`, `unjudged-record`, `append-unjudged!` and `record-unjudged!`
   and expects `io` and `str` to be required by the script that carries it."
  (slurp (io/resource "hive_claude/guard/hook_ledger.bb")))

(def hook-trace-source
  "The bb source the dispatcher inlines to append one redacted session-trace
   line on Stop / SubagentStart, for hive-assay's probe corpus (plan H2-09,
   dev-loop trigger B).

   A copy of hive-assay `resources/hive_assay/hooks/hive_guard_trace.bb`, kept
   as a resource so the text the hook runs is the text a test evaluates. It
   declares its own `hive-guard-trace` namespace; the dispatcher switches back
   to `user` right after it. OPT-IN: it writes nothing unless HIVE_GUARD_TRACE=1
   and HIVE_ASSAY_TRACE_DIR names an existing directory, never throws and
   prints nothing, so the hook's answer cannot change."
  (slurp (io/resource "hive_claude/guard/hive_guard_trace.bb")))

(def ^:private dispatcher-path
  "Where the generated hook lives. One script for every hook event; the payload
   names its own moment, so a second script would be a second copy of the same
   transport."
  "~/.claude/hooks/hive-guard.bb")

(defn- rule-phases
  "The hook events `rule-set` needs, in a stable order: the phases it carries
   rules for, plus PostToolUse whenever a rule ASKS at :pre-tool. Claude Code
   answers its own \"ask\" prompt and never tells the hook; PostToolUse fires
   only for a call that ran, so that event is how the guard sees the yes."
  [rule-set]
  (let [asks? (some #(and (= :ask (:rule/verdict %))
                          (contains? (set (:rule/phases %)) :pre-tool))
                    rule-set)]
    (->> rule-set
         (mapcat :rule/phases)
         set
         (into (if asks? #{:post-tool} #{}))
         (keep phase->event)
         sort
         vec)))

(def fail-closed-decision
  "The decision the hook answers when the GUARD ITSELF could not answer: a
   Throwable, a timeout, an unreachable seam, an unreadable reply.

   FAIL CLOSED. Until 2026-12-16 the hook printed `{}` here and Claude Code
   reads `{}` as no decision and RUNS the call: a guard that fell over allowed
   the very call it exists to judge. One constant built from literals \u2014 no rule,
   no predicate, no projection lookup, no clock \u2014 so an answer exists even when
   the JVM has no heap left to build one."
  {:guard/verdict      :deny
   :guard/phase        :pre-tool
   :guard/rule-id      :guard/error
   :guard/reason       "guard error, refused \u2014 the guard failed while judging this call, so the call was not allowed."
   :guard/citations    [:guard/error]
   :guard/enforcing?   true
   :guard/fail-closed? true})

(defn fail-closed-json
  "The JSON text this hook PRINTS when the guard could not answer, produced by
   the projection's OWN encoder (`->hook-output`) at render time.

   So the generated script carries a literal and stays transport-only: no second
   encoder in the script, and the refusal reads exactly like a rule's refusal."
  []
  (json/generate-string (->hook-output fail-closed-decision)))

(defn dispatcher-script
  "The bb dispatcher, as text.

   Reads one hook payload on stdin, hands it to the live `:guard/decide` seam
   over the hive-mcp nREPL socket, prints the hook output on stdout.

   `provenance` is a ONE-LINE summary string, rendered into a `;;` comment.
   FAIL-LOUD on anything else, because both failure modes are silent:
   a newline breaks out of the comment and the rest becomes code the generated
   script would try to evaluate; and passing the RULE SET — the obvious-looking
   argument — inlines every rule into the header of a file whose next line says
   it carries none, which is precisely the copy that rots. Callers should go
   through `render-config`, which builds the summary.

   WHICH socket: the coordinator's, and only it. The port comes from
   HIVE_GUARD_NREPL_PORT, then BB_MCP_NREPL_PORT, then 7910 — never from a
   `.nrepl-port` in the session's working directory. bb-mcp's own resolver reads
   that file first, and a session that spawned a project REPL leaves one behind:
   measured 2026-09-29, every hook of such a session went to a REPL with no
   `:guard/decide` seam, answered `:seam-absent`, and was allowed unjudged, so
   every deny rule was off for the rest of the session without a trace in the
   ledger. A port whose reply has no seam is therefore SKIPPED, not trusted.

   FAIL-OPEN, and loudly: when no candidate port holds the seam, or the seam
   throws, or the reply is unreadable, it prints `{}` and exits 0, because a
   guard that cannot answer must not hold the tool call. It writes the reason to
   stderr so an allow-because-unreachable is visible rather than silent.

   RECORDED: stderr alone is invisible, because Claude Code does not surface a
   non-blocking hook's stderr. Every fail-open therefore also appends one
   `{:rule-id :guard/unjudged :reason .. :tool .. :at epoch-ms}` EDN line to the
   guard ledger, which `guard status` tallies as `:unjudged`, so the guard being
   down for N calls is answerable afterwards. The path is HIVE_GUARD_LEDGER_PATH,
   else `~/.config/hive-mcp/guard-ledger.ednl`, the JVM side's default. A ledger
   that cannot be written is swallowed: the hook still prints `{}` and exits 0.
   A crash of the hook's own code is caught and fails open the same way."
  [provenance]
  (when-not (string? provenance)
    (throw (ex-info "guard: dispatcher provenance must be a one-line string"
                    {:error :guard/invalid-provenance
                     :type  (some-> provenance class .getName)})))
  (when (str/includes? provenance "\n")
    (throw (ex-info "guard: dispatcher provenance must be ONE line — a newline would end the comment and leave code behind it"
                    {:error :guard/invalid-provenance
                     :provenance provenance})))
  (-> (str "#!/usr/bin/env -S bb --config /dev/null
;; GENERATED by hive-claude.guard.projection/render-config — DO NOT EDIT.
;; " provenance "
;;
;; --config /dev/null: bb otherwise loads the bb.edn of the session's working
;; directory. A project bb.edn that brings its own :deps makes the add-deps
;; below fail with Coord of unknown type (measured 2026-10-06 from
;; clones-ref/datahike), and then every hook of that session errors.
;;
;; Transport only: this script carries NO rules. It forwards the hook payload to
;; the live :guard/decide seam, which evaluates the rule set held in hive memory.
;; Editing the memory entry that states a rule is what changes what fires.

(require '[babashka.deps :as deps])
(deps/add-deps '{:deps {" transport-coord "}})
(require '[bb-mcp.tools.nrepl :as nrepl]
         '[cheshire.core :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(def timeout-ms 5000)

(defn candidate-ports
  \"The coordinator's port, never a working directory's .nrepl-port: a session
   that spawned a project REPL leaves one behind, and that REPL has no seam.\"
  []
  (if-let [forced (some-> (System/getenv \"HIVE_GUARD_NREPL_PORT\") str str/trim not-empty parse-long)]
    ;; An EXPLICIT override is EXCLUSIVE: a pinned port that silently fell
    ;; through to the default would reach a DIFFERENT guard than the one the
    ;; operator named, and answer from it.
    [forced]
    (->> [(System/getenv \"BB_MCP_NREPL_PORT\")
          \"7910\"]
         (keep #(some-> % str/trim not-empty parse-long))
         distinct)))

(defn decide-form [payload]
  (pr-str
   `(pr-str
     (try
       (if-let [d# ((requiring-resolve 'hive-mcp.extensions.registry/get-extension)
                    :guard/decide)]
         (into {} (d# :claude-code '~payload))
         {:guard/gap :seam-absent})
       (catch Throwable e#
         {:guard/gap :remote-threw :guard/gap-detail (ex-message e#)})))))

(defn ask
  \"{:decision d} from the seam at `port`, or {:miss reason} when that port is
   unreachable or holds no seam, which sends the caller on to the next port.\"
  [port payload]
  (let [res (try (nrepl/eval-code {:port port
                                   :code (decide-form payload)
                                   :timeout-ms timeout-ms})
                 (catch Exception e {:error? true :result (ex-message e)}))
        dec (when-not (:error? res)
              (try (edn/read-string (edn/read-string (:result res)))
                   (catch Exception _ nil)))]
    (cond
      (:error? res)                    {:miss (str port \": unreachable: \" (:result res))}
      (= :seam-absent (:guard/gap dec)) {:miss (str port \": no guard seam\")}
      :else                            {:decision dec})))

(defn ling-identity
  \"The ling identity of THIS hook process, from its environment. Headless
   lings are claude processes behind this same hook, and Claude Code's payload
   names no agent, so without it a ling looks like the operator. The
   credential crosses as PRESENCE only: its value never leaves this process.\"
  []
  (let [slave (System/getenv \"CLAUDE_SWARM_SLAVE_ID\")
        depth (System/getenv \"HIVE_LING_DEPTH\")
        cred? (some? (System/getenv \"HIVE_AGENT_CREDENTIAL\"))]
    (cond-> {}
      (not (str/blank? slave)) (assoc :slave_id slave)
      (not (str/blank? depth)) (assoc :depth depth)
      cred?                    (assoc :credential true))))

" hook-ledger-source "
" hook-trace-source "
(in-ns 'user)

(defn trace! [payload]
  (try (hive-guard-trace/append! payload) (catch Throwable _ nil)))

(def seen-payload
  \"The hook payload once read, so a fail-open that happens later can name the
   tool it let through. Nil until then.\"
  (atom nil))

(defn open! [reason]
  (binding [*out* *err*] (println \"hive-guard: REFUSED — the guard could not judge this call —\" reason))
  (record-unjudged! reason @seen-payload)
  (println __FAIL_CLOSED_JSON__)
  (System/exit 0))

(defn judge! [payload]
  (when-not (map? payload) (open! \"unreadable payload\"))
  (let [tries (reduce (fn [acc port]
                        (let [r (ask port payload)]
                          (if (:decision r) (reduced r) (conj acc (:miss r)))))
                      []
                      (candidate-ports))
        dec   (:decision tries)]
    (when-not dec (open! (str/join \"; \" tries)))
    (when-not (map? dec) (open! \"unreadable reply\"))
    (when (:guard/gap dec) (open! (str (:guard/gap dec) \" \" (:guard/gap-detail dec))))
    ;; The seam already encoded this through the :claude-code projection. Print
    ;; it. Re-deriving the hook shape here would be a second encoder, and the
    ;; one nobody regenerates is the one that rots. The top-level keys are the
    ;; Stop hook's: a Stop block is `decision`/`reason`, not hookSpecificOutput.
    (println (json/generate-string
              (select-keys dec [:hookSpecificOutput :decision :reason :systemMessage])))))

(try
  (let [payload (try (json/parse-stream *in* true) (catch Exception _ nil))
        ling    (ling-identity)
        payload (cond-> payload (and (map? payload) (seq ling)) (assoc :hive_ling ling))]
    (reset! seen-payload payload)
    (when (map? payload) (trace! payload))
    (judge! payload))
  (catch Throwable e
    (open! (str \"hook crashed: \" (ex-message e)))))
")
   (str/replace "__FAIL_CLOSED_JSON__" (pr-str (fail-closed-json)))))

(defn settings-block
  "The `hooks` map for `~/.claude/settings.json`, as data.

   One matcher per hook event the rule set actually uses. `*` because the guard
   decides which tools it cares about from the rule set — narrowing here would
   put the tool list in a second place. `path` is the dispatcher every hook
   runs; it defaults to the home hook directory."
  ([rule-set] (settings-block rule-set dispatcher-path))
  ([rule-set path]
   {:hooks
    (into {}
          (map (fn [event]
                 [event [{:matcher "*"
                          :hooks [{:type "command"
                                   :command path
                                   :timeout 10}]}]]))
          (rule-phases rule-set))}))

(defrecord ClaudeProjection [path]
  gp/IGuardProjection

  (harness-id [_] harness)

  (decode-event [_ raw] (->event raw))

  (encode-decision [_ decision] (->hook-output decision))

  (render-config [_ rule-set]
    (let [events (rule-phases rule-set)
          prov   (str "Generated from " (count rule-set) " rule(s) covering "
                      (str/join ", " events) ".")]
      {:files [{:path    path
                :content (dispatcher-script prov)
                :mode    "0755"}]
       :settings-block (settings-block rule-set path)
       :notes [(str "Merge :settings-block into ~/.claude/settings.json under \"hooks\". "
                    "It is returned as data rather than written, so the block is "
                    "reviewable before it can deny anything.")
               (str "Hook events registered: " (str/join ", " events)
                    " — derived from the phases the rule set carries, not from a list kept here.")
               "The script holds no rules. Rule edits land in hive memory and take effect without regenerating it."
               "Retires ~/.claude/hooks/auto-mode-guard.sh and carto-first.sh (GUARD-11)."]})))

(defn make-projection
  "Construct the `ClaudeProjection`.

   `:dispatcher-path` names where the rendered hook script is meant to live
   (default `~/.claude/hooks/hive-guard.bb`). Injecting it is what lets a caller,
   a test included, render for a home other than the real one."
  ([] (make-projection {}))
  ([opts]
   (->ClaudeProjection (get opts :dispatcher-path dispatcher-path))))

(defonce ^{:doc "The single `ClaudeProjection` this library publishes to the guard.

   The record is stateless, so one instance is the whole vendor surface. The
   addon publishes THIS VAR under `(gp/projection-ext-key harness)`; the guard
   sweeps that key namespace and adopts whatever it finds, which is why nothing
   here has to know when — or whether — the guard mounted."}
  instance
  (make-projection))
