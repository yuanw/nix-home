-- |
-- Module      : PStack.NoComments
-- Description : pstack /no-comments — Comment Sicko + independent inspector +
--               atMost 1 retry + architect sketch + root-cause fix + human
--               gate for constraint encodings.
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RebindableSyntax #-}

module PStack.NoComments
  ( noCommentsProgram,
    noCommentsDoc,
    noCommentsHelp,
    noCommentsScript,
  )
where

import Agentic.Workflow
import qualified Agentic.Workflow.Do as W
import Data.String (fromString)
import Data.Text (Text)
import PStack.Evidence (gitDiff, gitDiffNames)
import PStack.Parties (codeRole, judgeRole, owner)
import PStack.Rubrics
  ( architectRubric,
    commentSickoRubric,
    corePrinciples,
    flagSpec,
    unslopRule,
    verdictSpec,
  )
import Prelude

noCommentsDoc :: Text
noCommentsDoc = "pstack /no-comments: Comment Sicko pass, independent inspection (atMost 1 retry), architect sketch, fix, and constraint-encoding gate"

inspectorBrief :: Text
inspectorBrief =
  [wft|
  Inspect Comment Sicko's report against the scoped diff.
  Reject (OBJECTION) if:
  - It proposes editing application code directly instead of flagging MUST KILL.
  - It escapes the scoped files.
  - It proposes deleting an exception-protected comment (license header, public
    API doc, proven external dependency/vendor gotcha, or style-only ignore).
  - It misses a correctness/safety lint or type suppression in the diff.
  - It keeps an unverified "IMPORTANT" or "do not remove" claim without proof.

  Otherwise APPROVE.|]

rerunSickoBrief :: Text
rerunSickoBrief =
  [wft|
  Your previous Comment Sicko report was rejected by the inspector. Fix every
  named defect below and produce a clean, strictly in-scope report.|]

applyFixesBrief :: Text
applyFixesBrief =
  [wft|
  Apply the accepted /no-comments plan to the working tree:
  1. Delete every accepted non-exception comment.
  2. Implement the smallest root-cause fix in scope for every accepted MUST KILL
     workaround or safety suppression, following the architect sketch.
  3. Do NOT touch constraint comments awaiting owner approval yet.
  4. Never widen scope outside the listed files and never bolt on symptom guards.

  Reply DONE with a compact summary of files touched and deletion count.|]

encodeConstraintsBrief :: Text
encodeConstraintsBrief =
  [wft|
  The owner approved encoding the flagged constraint comments.
  For each in-scope constraint comment, add the cheapest structural enforcement
  (type, runtime assertion, test, or lint rule) and delete the comment.
  Reply DONE with the encodings added.|]

reportBrief :: Text
reportBrief =
  [wft|
  Write the final /no-comments report covering:
  - deletion count and touched files
  - kept exceptions
  - architect sketch (if any)
  - root-cause fixes applied
  - constraint encodings applied or left open|]

unsettledReportBrief :: Text
unsettledReportBrief =
  [wft|
  /no-comments stopped without editing any files because Comment Sicko's report
  failed independent inspection twice. Report the rejected findings and open
  defects clearly so the operator can intervene.|]

noCommentsProgram :: ParameterizedOf 'CodeText
noCommentsProgram =
  taking (input "scope" :> noInputs) \scope ->
    workflow W.do
      diff <- ask (gitDiff scope) [wf|Capture diff for /no-comments.|]
      files <- ask (gitDiffNames scope) [wf|Capture file list for /no-comments.|]

      initialAudit <- ask (codeRole (model "comment-sicko")) [wf|
          {commentSickoRubric}

          Changed files:
          {files}

          Diff:
          {diff}|]

      checked <- revising initialAudit (atMost 1) \audit -> W.do
        verdict <- ask (judgeRole (model "comment-inspector")) [wf|
            {inspectorBrief}

            Scoped files:
            {files}

            Diff:
            {diff}

            Comment Sicko report:
            {audit}

            {verdictSpec}|]
        amend (ask (codeRole (model "comment-sicko")) [wf|
            {rerunSickoBrief}

            {commentSickoRubric}

            Inspector objections:
            {verdict}

            Prior report:
            {audit}

            Diff:
            {diff}|])

      case checked of
        Settled accepted -> W.do
          sketch <- ask (judgeRole (model "no-comments-architect")) [wf|
              {architectRubric}

              {corePrinciples}

              Accepted Comment Sicko report:
              {accepted}

              Diff:
              {diff}|]

          act (tool "comment-fix") [wf|
              {applyFixesBrief}

              {corePrinciples}

              Accepted report:
              {accepted}

              Architect sketch:
              {sketch}|]

          encodeOk <- confirm owner [wf|
              Encode the flagged constraint comments (e.g. "do not remove") as
              types, tests, or lint rules and delete those comments?

              Accepted report:
              {accepted}

              {flagSpec}|]

          if encodeOk
            then W.do
              act (tool "constraint-encoder") [wf|
                  {encodeConstraintsBrief}

                  Accepted report:
                  {accepted}|]
              rep <- ask (judgeRole (model "no-comments-reporter")) [wf|
                  {reportBrief}

                  {unslopRule}

                  Constraint encodings: APPROVED AND APPLIED.
                  Accepted report:
                  {accepted}

                  Architect sketch:
                  {sketch}|]
              answer rep
            else W.do
              rep <- ask (judgeRole (model "no-comments-reporter")) [wf|
                  {reportBrief}

                  {unslopRule}

                  Constraint encodings: DECLINED BY OWNER (report open).
                  Accepted report:
                  {accepted}

                  Architect sketch:
                  {sketch}|]
              answer rep

        Unsettled lastAudit -> W.do
          rep <- ask (judgeRole (model "no-comments-reporter")) [wf|
              {unsettledReportBrief}

              {unslopRule}

              Last audit:
              {lastAudit}|]
          answer rep

noCommentsScript :: [(Text, Text)]
noCommentsScript =
  [ ("Capture diff", "diff --git a/app.ts b/app.ts\n+// increment x\n+x += 1"),
    ("Capture file list", "app.ts"),
    (commentSickoRubric, "Yes... Ha ha ha... Yes!\nTouched: app.ts\nDeletions: 1 (// increment x)\nMUST KILL: none\nConstraints: none\nKept: none"),
    (inspectorBrief, "APPROVE"),
    (rerunSickoBrief, "Yes... Ha ha ha... Yes!\nTouched: app.ts\nDeletions: 1\nMUST KILL: none"),
    (architectRubric, "No architectural reshape needed; trivial comment deletion only."),
    (applyFixesBrief, "DONE — deleted 1 narration comment in app.ts."),
    ("Encode the flagged constraint comments", "NO"),
    (encodeConstraintsBrief, "DONE — no constraints to encode."),
    (reportBrief, "Deleted 1 narration comment in app.ts. No MUST KILL refactors or open constraints."),
    (unsettledReportBrief, "Comment Sicko failed inspection twice; no files were modified.")
  ]

noCommentsHelp :: Text
noCommentsHelp =
  [wft|
  pstack `/no-comments` compiled as a priced agent-cat workflow:

  1. Captures the scoped diff and file list via `git` receipts.
  2. Runs Comment Sicko (read-only `consult`) and checks its report with an
     independent inspector (`atMost 1` retry; two rejections stop with zero
     edits).
  3. Produces an `/architect` sketch for any accepted `MUST KILL` workarounds.
  4. Applies deletions and minimal root-cause fixes via `act (tool "comment-fix")`.
  5. Asks `person "owner"` via `confirm` before encoding constraint comments.

  **Inputs.**

  * `scope` — git diff target (e.g. `main..HEAD`), or empty for working tree
    against `HEAD`.

  **Examples.**

  ```sh
  pstack-wf cost no-comments
  pstack-wf run no-comments --scripted --input-arg scope=
  pstack-wf run no-comments --engine acp --adapter "$(command -v pi-acp)" --model dgx-spark/Inkling-2-Mini --effort high --input-arg scope=
  ```
  |]
