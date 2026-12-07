-- |
-- Module      : PStack.BugFix
-- Description : pstack bug-fix playbook — baseline repro receipt, root-cause
--               hypothesis + critique (1 retry), architect plan, implement
--               fix, post-fix repro receipt, and verbatim before/after reply.
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module PStack.BugFix
  ( bugFix,
    bugFixDoc,
  )
where

import Agentic
import qualified Data.Text as T
import PStack.Evidence (gitDiff, gitLogRecent, gitStatus, reproCommand)
import PStack.Parties (codeRole, judgeRole)
import PStack.Rubrics (architectRubric, corePrinciples, unslopRule, verdictSpec)

bugFixDoc :: Text
bugFixDoc = "pstack bug-fix playbook: baseline repro receipt, root-cause diagnosis, architect plan, fix, and post-fix repro verification"

investigateBrief :: Text
investigateBrief =
  [prompt|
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
  [prompt|
  Review this root-cause diagnosis and fix plan against pstack principles.
  Object (OBJECTION) if:
  - The diagnosis guesses instead of tying to the baseline repro evidence.
  - The fix bolts on a defensive guard instead of fixing the root cause.
  - The fix widens scope beyond the smallest justified change.

  Otherwise APPROVE.|]

revisePlanBrief :: Text
revisePlanBrief =
  [prompt|
  Revise the root-cause diagnosis and fix plan to address every objection below.
  Keep only what the runtime evidence justifies.|]

implementBrief :: Text
implementBrief =
  [prompt|
  Implement the approved root-cause fix in the working tree:
  1. When a cheap local test path exists, add a failing regression test first
     (TDD / sequence-verifiable-units).
  2. Apply the smallest root-cause fix that follows the architecture sketch.
  3. Do not ship speculative guards or unrelated refactors.

  Reply DONE with the files changed.|]

verifyReportBrief :: Text
verifyReportBrief =
  [prompt|
  Write the final pstack bug-fix reply with four sections:
  - What was broken
  - Root cause
  - Fix (citing the actual post-fix diff)
  - Verification (paste the baseline failing repro output and post-fix repro
    output verbatim; if EXIT_CODE is still nonzero, flag it explicitly as NOT
    FIXED instead of claiming success).|]

unsettledBrief :: Text
unsettledBrief =
  [prompt|
  The root-cause plan did not pass independent critique within the revision
  bound, so no files were modified. Summarize the surviving hypotheses, the
  outstanding objections, and what additional instrumentation or repro data is
  needed next.|]

-- | Parse "symptom [| repro [| scope]]".
parseArg :: Text -> (Text, Text, Text)
parseArg raw =
  case map T.strip (T.splitOn "|" raw) of
    (s : r : sc : _) -> (s, r, sc)
    [s, r] -> (s, r, "")
    [s] -> (s, "", "")
    [] -> ("", "", "")

scopeNote :: Text -> Text
scopeNote raw
  | T.null (T.strip raw) = "(no subsystem hint provided)"
  | otherwise = T.strip raw

bugFix :: Text -> Workflow Text
bugFix rawArg = do
  let (symptom, repro, scopeIn) = parseArg rawArg
      scopeText = scopeNote scopeIn

  baseline <- ask (text (reproCommand repro `redraw` 0) [prompt|Run baseline reproduction command before any edits.|])
  status <- ask (text gitStatus [prompt|Capture working tree status before edits.|])
  commits <- ask (text gitLogRecent [prompt|Capture recent commits for regression history.|])

  draftPlan <-
    ask
      ( text
          (judgeRole (model "bug-investigator"))
          [prompt|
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
      )

  let critique plan =
        ask
          ( verdict
              (judgeRole (model "bug-plan-critic"))
              [prompt|
                {criticBrief}

                {corePrinciples}

                Symptom:
                {symptom}

                Baseline repro output:
                {baseline}

                Proposed diagnosis and fix plan:
                {plan}

                {verdictSpec}|]
          )

      amendPlan plan obj =
        ask
          ( text
              (judgeRole (model "bug-investigator"))
              [prompt|
                {revisePlanBrief}

                Objections:
                {obj}

                Prior plan:
                {plan}

                Baseline repro output:
                {baseline}|]
          )

  checkedPlan <- revising 1 draftPlan critique amendPlan

  case checkedPlan of
    Settled approvedPlan -> do
      sketch <-
        ask
          ( text
              (judgeRole (model "bug-architect"))
              [prompt|
                {architectRubric}

                {corePrinciples}

                Approved diagnosis and fix plan:
                {approvedPlan}|]
          )

      act
        (tool "bug-implementer")
        [prompt|
          {implementBrief}

          {corePrinciples}

          Approved plan:
          {approvedPlan}

          Architecture sketch:
          {sketch}|]

      afterRepro <- ask (text (reproCommand repro `redraw` 1) [prompt|Re-run reproduction command after the fix.|])
      afterDiff <- ask (text (gitDiff "") [prompt|Capture post-fix diff against HEAD.|])

      ask
        ( text
            (codeRole (model "bug-verifier"))
            [prompt|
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
        )
    other -> do
      let lastPlan = candidate other
      ask
        ( text
            (judgeRole (model "bug-verifier"))
            [prompt|
              {unsettledBrief}

              {unslopRule}

              Symptom:
              {symptom}

              Baseline repro output:
              {baseline}

              Last draft plan:
              {lastPlan}|]
        )
