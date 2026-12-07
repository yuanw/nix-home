-- |
-- Module      : PStack.Interrogate
-- Description : pstack /interrogate — 3-model adversarial review with rerun proof.
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module PStack.Interrogate
  ( interrogate,
    interrogateDoc,
  )
where

import Agentic
import qualified Data.Text as T
import PStack.Evidence (gitDiff, gitDiffNames, gitLogRecent, readVerifyLedger, verifyLedgerPath)
import PStack.Parties (judgeRole, panelFable, panelGemini, panelOpus)
import PStack.Rubrics (interrogateAdversaryRubric, unslopRule)

interrogateDoc :: Text
interrogateDoc = "pstack /interrogate: 3-model adversarial review keeping only findings proven by a run"

frameBrief :: Text
frameBrief =
  [prompt|
  Restate the intent of this change in your own words from the caller's intent
  note, recent commits, and diff. Keep it to 3-5 declarative sentences so
  adversaries know what behavior must hold.|]

verifyBrief :: Text
verifyBrief =
  [prompt|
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
  [prompt|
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

-- | Parse "[scope] | [intent]" (or a single revspec / intent note).
parseArg :: Text -> (Text, Text)
parseArg raw =
  case T.breakOn "|" (T.strip raw) of
    (lhs, rhs)
      | not (T.null rhs) -> (T.strip lhs, T.strip (T.drop 1 rhs))
    _ ->
      let s = T.strip raw
       in if T.null s
            then ("", "")
            else if length (T.words s) == 1 && (".." `T.isInfixOf` s || "HEAD" `T.isPrefixOf` s)
              then (s, "")
              else ("", s)

intentNote :: Text -> Text
intentNote raw
  | T.null (T.strip raw) = "(not explicitly provided — infer from commits and diff)"
  | otherwise = T.strip raw

interrogate :: Text -> Workflow Text
interrogate rawArg = do
  let (scope, intentIn) = parseArg rawArg
      intentText = intentNote intentIn

  diff <- ask (text (gitDiff scope) [prompt|Capture frozen diff for interrogate.|])
  files <- ask (text (gitDiffNames scope) [prompt|Capture changed file list for interrogate.|])
  commits <- ask (text gitLogRecent [prompt|Capture recent commits for interrogate.|])

  intent <-
    ask
      ( text
          (judgeRole (model "interrogate-framer"))
          [prompt|
            {frameBrief}

            Caller intent:
            {intentText}

            Recent commits:
            {commits}

            Changed files:
            {files}

            Diff:
            {diff}|]
      )

  candidates <-
    panelText
      [ ( "fable",
          text
            (panelFable (model "adversary-fable"))
            [prompt|
              {interrogateAdversaryRubric}

              Intent:
              {intent}

              Changed files:
              {files}

              Diff:
              {diff}|]
        ),
        ( "opus",
          text
            (panelOpus (model "adversary-opus"))
            [prompt|
              {interrogateAdversaryRubric}

              Intent:
              {intent}

              Changed files:
              {files}

              Diff:
              {diff}|]
        ),
        ( "gemini",
          text
            (panelGemini (model "adversary-gemini"))
            [prompt|
              {interrogateAdversaryRubric}

              Intent:
              {intent}

              Changed files:
              {files}

              Diff:
              {diff}|]
        )
      ]

  act
    (tool "interrogate-verifier")
    [prompt|
      {verifyBrief}

      Intent:
      {intent}

      Adversary candidates:
      {candidates}|]

  verification <- ask (text readVerifyLedger [prompt|Read verification ledger from disk.|])

  ask
    ( text
        (judgeRole (model "interrogate-synthesizer"))
        [prompt|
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
    )
