-- |
-- Module      : PStack.Interrogate
-- Description : pstack /interrogate — 3-model adversarial review with rerun proof.
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RebindableSyntax #-}

module PStack.Interrogate
  ( interrogateProgram,
    interrogateDoc,
    interrogateHelp,
    interrogateScript,
  )
where

import Agentic.Workflow
import qualified Agentic.Workflow.Do as W
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as T
import PStack.Evidence (gitDiff, gitDiffNames, gitLogRecent, readVerifyLedger, verifyLedgerPath)
import PStack.Parties (judgeRole, panelFable, panelGemini, panelOpus)
import PStack.Rubrics (interrogateAdversaryRubric, unslopRule)
import Prelude

interrogateDoc :: Text
interrogateDoc = "pstack /interrogate: 3-model adversarial review keeping only findings proven by a run"

frameBrief :: Text
frameBrief =
  [wft|
  Restate the intent of this change in your own words from the caller's intent
  note, recent commits, and diff. Keep it to 3-5 declarative sentences so
  adversaries know what behavior must hold.|]

verifyBrief :: Text
verifyBrief =
  [wft|
  Verify every candidate finding from the three adversaries below by running
  its exact repro command against the current working tree (without modifying
  tracked files).

  Write a compact verification ledger to {verifyLedgerPath} containing, for
  each candidate:
  - adversary seat and finding title
  - exact command executed
  - exit code and verbatim stdout/stderr
  - whether the run actually reproduced a failure

  If all adversaries reported no findings, write "No candidates to verify." to
  {verifyLedgerPath}. Then reply DONE.|]

synthBrief :: Text
synthBrief =
  [wft|
  Synthesize the final /interrogate report.

  Keep a finding ONLY when the verification run proved the failure AND the
  failure breaks the stated intent. Drop everything unproven, style-only, or
  unrelated to intent. Merge findings that share a root cause.

  Output sections:
  - Intent: the restated intent.
  - Findings: for each verified finding, the command, its output, how it breaks
    the intent, and which adversary seats found it. Say "No verified findings."
    when none survive.
  - Dropped: for each adversary seat, count of dropped findings and why.|]

intentNote :: Text -> Text
intentNote raw
  | T.null (T.strip raw) = "(not explicitly provided — infer from commits and diff)"
  | otherwise = T.strip raw

interrogateProgram :: ParameterizedOf 'CodeText
interrogateProgram =
  taking (input "scope" :> input "intent" :> noInputs) \scope intentIn ->
    let intentText = intentNote intentIn
     in workflow W.do
          diff <- ask (gitDiff scope) [wf|Capture frozen diff for interrogate.|]
          files <- ask (gitDiffNames scope) [wf|Capture changed file list for interrogate.|]
          commits <- ask gitLogRecent [wf|Capture recent commits for interrogate.|]

          intent <- ask (judgeRole (model "interrogate-framer")) [wf|
              {frameBrief}

              Caller intent:
              {intentText}

              Recent commits:
              {commits}

              Changed files:
              {files}

              Diff:
              {diff}|]

          candidates <- panelText
            [ ( "fable",
                ask (panelFable (model "adversary-fable")) [wf|
                    {interrogateAdversaryRubric}

                    Intent:
                    {intent}

                    Changed files:
                    {files}

                    Diff:
                    {diff}|]
              ),
              ( "opus",
                ask (panelOpus (model "adversary-opus")) [wf|
                    {interrogateAdversaryRubric}

                    Intent:
                    {intent}

                    Changed files:
                    {files}

                    Diff:
                    {diff}|]
              ),
              ( "gemini",
                ask (panelGemini (model "adversary-gemini")) [wf|
                    {interrogateAdversaryRubric}

                    Intent:
                    {intent}

                    Changed files:
                    {files}

                    Diff:
                    {diff}|]
              )
            ]

          act (tool "interrogate-verifier") [wf|
              {verifyBrief}

              Intent:
              {intent}

              Adversary candidates:
              {candidates}|]

          verification <- ask readVerifyLedger [wf|Read verification ledger from disk.|]

          report <- ask (judgeRole (model "interrogate-synthesizer")) [wf|
              {synthBrief}

              {unslopRule}

              This is a read-only consult turn with no tool access. Do not call
              any tools.

              Intent:
              {intent}

              Adversary candidates:
              {candidates}

              Verification output:
              {verification}|]

          answer report

interrogateScript :: [(Text, Text)]
interrogateScript =
  [ ("Capture frozen diff", "diff --git a/foo.hs b/foo.hs\n+parse x = read x"),
    ("Capture changed file list", "foo.hs"),
    ("Capture recent commits", "abc1234 feat: add parser"),
    (frameBrief, "Parse untrusted user input safely without crashing on malformed strings."),
    (interrogateAdversaryRubric, "Title: Partial read crashes on empty input\nCommand: ghc -e 'read \"\" :: Int'\nExpected: Exception: Prelude.read: no parse"),
    (verifyBrief, "DONE"),
    ("Read verification ledger from disk", "Candidate: Partial read crashes on empty input\nExit: 1\nOutput: *** Exception: Prelude.read: no parse\nReproduced: YES"),
    (synthBrief, "Intent: Parse untrusted user input safely.\nFindings: Partial read crashes on empty input (fable, opus, gemini).\nDropped: 0.")
  ]

interrogateHelp :: Text
interrogateHelp =
  [wft|
  pstack `/interrogate` compiled as a priced agent-cat workflow:

  1. Freezes the diff, changed file list, and recent commits via `git` receipts.
  2. Frames the intent in plain language.
  3. Fans out across three independent adversary seats (`fable`, `opus`,
     `gemini-3.1-pro-preview`) in a `panelText` — all read-only `consult` asks.
  4. Runs a verifier tool turn to execute each candidate's repro command.
  5. Synthesizes only findings proven by the run that break the stated intent.

  **Inputs.**

  * `scope` — git diff target (e.g. `main..HEAD`, `HEAD~1`), or empty for
    staged + unstaged changes against `HEAD`.
  * `intent` — optional one-line description of intended behavior (empty to
    infer from commits and diff).

  **Examples.**

  ```sh
  # Price all paths before spending tokens
  pstack-wf cost interrogate

  # Rehearse offline with canned replies
  pstack-wf run interrogate --scripted --input-arg scope= --input-arg intent=

  # Run live with multi-model OpenRouter or hybrid persona
  pstack-wf run interrogate --persona openrouter --input-arg scope=main..HEAD --input-arg intent=
  ```
  |]
