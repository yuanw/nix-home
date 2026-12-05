-- |
-- Module      : PStack.BugFix
-- Description : pstack bug-fix playbook — baseline repro receipt, root-cause
--               hypothesis + critique (atMost 1), architect plan, implement
--               fix, post-fix repro receipt, and verbatim before/after reply.
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RebindableSyntax #-}

module PStack.BugFix
  ( bugFixProgram,
    bugFixDoc,
    bugFixHelp,
    bugFixScript,
  )
where

import Agentic.Workflow
import qualified Agentic.Workflow.Do as W
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import PStack.Evidence (gitDiff, gitLogRecent, gitStatus, reproCommand)
import PStack.Parties (codeRole, judgeRole)
import PStack.Rubrics (architectRubric, corePrinciples, unslopRule, verdictSpec)
import Prelude

bugFixDoc :: Text
bugFixDoc = "pstack bug-fix playbook: baseline repro receipt, root-cause diagnosis, architect plan, fix, and post-fix repro verification"

investigateBrief :: Text
investigateBrief =
  [wft|
  Diagnose the root cause scientifically from the symptom, baseline repro
  output, and recent git history.

  1. List candidate hypotheses.
  2. Eliminate hypotheses contradicted by the evidence until one surviving
     mechanism remains.
  3. Trace the defect to the first place the system went wrong (no symptom
     guards or belt-and-suspenders workarounds).
  4. State the exact file/symbol mechanism and minimal fix plan.|]

criticBrief :: Text
criticBrief =
  [wft|
  Review this root-cause diagnosis and fix plan against pstack principles.
  Object (OBJECTION) if:
  - The diagnosis guesses instead of tying to the baseline repro evidence.
  - The fix bolts on a defensive guard instead of fixing the root cause.
  - The fix widens scope beyond the smallest justified change.

  Otherwise APPROVE.|]

revisePlanBrief :: Text
revisePlanBrief =
  [wft|
  Revise the root-cause diagnosis and fix plan to address every objection below.
  Keep only what the runtime evidence justifies.|]

implementBrief :: Text
implementBrief =
  [wft|
  Implement the approved root-cause fix in the working tree:
  1. When a cheap local test path exists, add a failing regression test first
     (TDD / sequence-verifiable-units).
  2. Apply the smallest root-cause fix that follows the architecture sketch.
  3. Do not ship speculative guards or unrelated refactors.

  Reply DONE with the files changed.|]

verifyReportBrief :: Text
verifyReportBrief =
  [wft|
  Write the final pstack bug-fix reply with four sections:
  - What was broken
  - Root cause
  - Fix (citing the actual post-fix diff)
  - Verification (paste the baseline failing repro output and post-fix repro
    output verbatim; if EXIT_CODE is still nonzero, flag it explicitly as NOT
    FIXED instead of claiming success).|]

unsettledBrief :: Text
unsettledBrief =
  [wft|
  The root-cause plan did not pass independent critique within the revision
  bound, so no files were modified. Summarize the surviving hypotheses, the
  outstanding objections, and what additional instrumentation or repro data is
  needed next.|]

scopeNote :: Text -> Text
scopeNote raw
  | T.null (T.strip raw) = "(no subsystem hint provided)"
  | otherwise = T.strip raw

bugFixProgram :: ParameterizedOf 'CodeText
bugFixProgram =
  taking (input "symptom" :> input "repro" :> input "scope" :> noInputs) \symptom repro scopeIn ->
    let scopeText = scopeNote scopeIn
     in workflow W.do
          baseline <- ask (reproCommand repro `drawing` 0) [wf|Run baseline reproduction command before any edits.|]
          status <- ask gitStatus [wf|Capture working tree status before edits.|]
          commits <- ask gitLogRecent [wf|Capture recent commits for regression history.|]

          draftPlan <- ask (judgeRole (model "bug-investigator")) [wf|
              {investigateBrief}

              {corePrinciples}

              Symptom:
              {symptom}

              Subsystem hint:
              {scopeText}

              Baseline repro output:
              {baseline}

              Working tree status:
              {status}

              Recent commits:
              {commits}|]

          checkedPlan <- revising draftPlan (atMost 1) \plan -> W.do
            verdict <- ask (judgeRole (model "bug-plan-critic")) [wf|
                {criticBrief}

                {corePrinciples}

                Symptom:
                {symptom}

                Baseline repro output:
                {baseline}

                Proposed diagnosis and fix plan:
                {plan}

                {verdictSpec}|]
            amend (ask (judgeRole (model "bug-investigator")) [wf|
                {revisePlanBrief}

                Objections:
                {verdict}

                Prior plan:
                {plan}

                Baseline repro output:
                {baseline}|])

          case checkedPlan of
            Settled approvedPlan -> W.do
              sketch <- ask (judgeRole (model "bug-architect")) [wf|
                  {architectRubric}

                  {corePrinciples}

                  Approved diagnosis and fix plan:
                  {approvedPlan}|]

              act (tool "bug-implementer") [wf|
                  {implementBrief}

                  {corePrinciples}

                  Approved plan:
                  {approvedPlan}

                  Architecture sketch:
                  {sketch}|]

              afterRepro <- ask (reproCommand repro `drawing` 1) [wf|Re-run reproduction command after the fix.|]
              afterDiff <- ask (gitDiff "") [wf|Capture post-fix diff against HEAD.|]

              report <- ask (codeRole (model "bug-verifier")) [wf|
                  {verifyReportBrief}

                  {unslopRule}

                  Symptom:
                  {symptom}

                  Approved plan:
                  {approvedPlan}

                  Baseline repro output:
                  {baseline}

                  Post-fix repro output:
                  {afterRepro}

                  Post-fix diff:
                  {afterDiff}|]

              answer report

            Unsettled lastPlan -> W.do
              report <- ask (judgeRole (model "bug-verifier")) [wf|
                  {unsettledBrief}

                  {unslopRule}

                  Symptom:
                  {symptom}

                  Baseline repro output:
                  {baseline}

                  Last draft plan:
                  {lastPlan}|]
              answer report

bugFixScript :: [(Text, Text)]
bugFixScript =
  [ ("Run baseline reproduction command", "FAIL: expected 0, got 1\nEXIT_CODE=1"),
    ("Capture working tree status", ""),
    ("Capture recent commits", "def5678 feat: add scroll handler"),
    (investigateBrief, "Root cause: timer interval is not cleared on idle, drifting every 750ms."),
    (criticBrief, "APPROVE"),
    (revisePlanBrief, "Root cause confirmed: clear idle timer on teardown."),
    (architectRubric, "Clear timer handle inside stopIdleLoop; no extra state flags."),
    (implementBrief, "DONE — updated scroll.ts and added regression test."),
    ("Re-run reproduction command after the fix", "PASS: 1 passed\nEXIT_CODE=0"),
    ("Capture post-fix diff", "diff --git a/scroll.ts b/scroll.ts\n+clearInterval(timer);"),
    (verifyReportBrief, "What was broken: idle scroll drifted every 750ms.\nRoot cause: leaked interval timer.\nFix: clearInterval(timer).\nVerification: EXIT_CODE=1 -> EXIT_CODE=0."),
    (unsettledBrief, "Diagnosis did not pass critique; no files modified.")
  ]

bugFixHelp :: Text
bugFixHelp =
  [wft|
  pstack `bug-fix` playbook compiled as a priced agent-cat workflow:

  1. Runs the operator-supplied `repro` command as a program-authored receipt
     (`drawing 0`) alongside `git status` and recent commits.
  2. Diagnoses the root cause and critiques the plan against pstack principles
     (`atMost 1` revision; stops with zero edits if critique remains unsettled).
  3. Produces a minimal `/architect` sketch before any file write.
  4. Implements the regression test + root-cause fix via `act (tool "bug-implementer")`.
  5. Re-runs the exact `repro` command (`drawing 1`, bypassing memoization) and
     captures `git diff HEAD`, then reports verbatim before/after evidence.

  **Inputs.**

  * `symptom` — description of the defect.
  * `repro` — shell command that reproduces the bug (e.g. `pytest tests/test_x.py`).
  * `scope` — optional file or subsystem hint.

  **Examples.**

  ```sh
  pstack-wf cost bug-fix
  pstack-wf run bug-fix --scripted --input-arg symptom='scroll drifts' --input-arg repro='npm test' --input-arg scope=
  pstack-wf run bug-fix --engine acp --adapter "$(command -v pi-acp)" --model dgx-spark/Inkling-2-Mini --effort high \
    --input-arg symptom='scroll drifts every 750ms' --input-arg repro='npm test -- scroll' --input-arg scope='src/scroll.ts'
  ```
  |]
