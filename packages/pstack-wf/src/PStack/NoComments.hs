-- |
-- Module      : PStack.NoComments
-- Description : pstack /no-comments — Comment Sicko + independent inspector +
--               bounded retry + architect sketch + root-cause fix + human
--               gate for constraint encodings.
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module PStack.NoComments
  ( noComments,
    noCommentsDoc,
  )
where

import Agentic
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

noCommentsDoc :: Text
noCommentsDoc = "pstack /no-comments: Comment Sicko pass, independent inspection (1 retry), architect sketch, fix, and constraint-encoding gate"

inspectorBrief :: Text
inspectorBrief =
  [prompt|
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
  [prompt|
  Your previous Comment Sicko report was rejected by the inspector. Fix every
  named defect below and produce a clean, strictly in-scope report.|]

applyFixesBrief :: Text
applyFixesBrief =
  [prompt|
  Apply the accepted /no-comments plan to the working tree:
  1. Delete every accepted non-exception comment.
  2. Implement the smallest root-cause fix in scope for every accepted MUST KILL
     workaround or safety suppression, following the architect sketch.
  3. Do NOT touch constraint comments awaiting owner approval yet.
  4. Never widen scope outside the listed files and never bolt on symptom guards.

  Reply DONE with a compact summary of files touched and deletion count.|]

encodeConstraintsBrief :: Text
encodeConstraintsBrief =
  [prompt|
  The owner approved encoding the flagged constraint comments.
  For each in-scope constraint comment, add the cheapest structural enforcement
  (type, runtime assertion, test, or lint rule) and delete the comment.
  Reply DONE with the encodings added.|]

reportBrief :: Text
reportBrief =
  [prompt|
  Write the final /no-comments report covering:
  - deletion count and touched files
  - kept exceptions
  - architect sketch (if any)
  - root-cause fixes applied
  - constraint encodings applied or left open|]

unsettledReportBrief :: Text
unsettledReportBrief =
  [prompt|
  /no-comments stopped without editing any files because Comment Sicko's report
  failed independent inspection twice. Report the rejected findings and open
  defects clearly so the operator can intervene.|]

noComments :: Text -> Workflow Text
noComments scope = do
  diff <- ask (text (gitDiff scope) [prompt|Capture diff for /no-comments.|])
  files <- ask (text (gitDiffNames scope) [prompt|Capture file list for /no-comments.|])

  initialAudit <-
    ask
      ( text
          (codeRole (model "comment-sicko"))
          [prompt|
            {commentSickoRubric}

            Changed files:
            {files}

            Diff:
            {diff}|]
      )

  let inspect audit =
        ask
          ( verdict
              (judgeRole (model "comment-inspector"))
              [prompt|
                {inspectorBrief}

                Scoped files:
                {files}

                Diff:
                {diff}

                Comment Sicko report:
                {audit}

                {verdictSpec}|]
          )

      amendAudit audit obj =
        ask
          ( text
              (codeRole (model "comment-sicko"))
              [prompt|
                {rerunSickoBrief}

                {commentSickoRubric}

                Inspector objections:
                {obj}

                Prior report:
                {audit}

                Diff:
                {diff}|]
          )

  checked <- revising 1 initialAudit inspect amendAudit

  case checked of
    Settled accepted -> do
      sketch <-
        ask
          ( text
              (judgeRole (model "no-comments-architect"))
              [prompt|
                {architectRubric}

                {corePrinciples}

                Accepted Comment Sicko report:
                {accepted}

                Diff:
                {diff}|]
          )

      act
        (tool "comment-fix")
        [prompt|
          {applyFixesBrief}

          {corePrinciples}

          Accepted report:
          {accepted}

          Architect sketch:
          {sketch}|]

      encodeOk <-
        ask
          ( flag
              owner
              [prompt|
                Encode the flagged constraint comments (e.g. "do not remove") as
                types, tests, or lint rules and delete those comments?

                Accepted report:
                {accepted}

                {flagSpec}|]
          )

      if encodeOk
        then do
          act
            (tool "constraint-encoder")
            [prompt|
              {encodeConstraintsBrief}

              Accepted report:
              {accepted}|]
          ask
            ( text
                (judgeRole (model "no-comments-reporter"))
                [prompt|
                  {reportBrief}

                  {unslopRule}

                  Constraint encodings: APPROVED AND APPLIED.
                  Accepted report:
                  {accepted}

                  Architect sketch:
                  {sketch}|]
            )
        else
          ask
            ( text
                (judgeRole (model "no-comments-reporter"))
                [prompt|
                  {reportBrief}

                  {unslopRule}

                  Constraint encodings: DECLINED BY OWNER (report open).
                  Accepted report:
                  {accepted}

                  Architect sketch:
                  {sketch}|]
            )
    other -> do
      let lastAudit = candidate other
      ask
        ( text
            (judgeRole (model "no-comments-reporter"))
            [prompt|
              {unsettledReportBrief}

              {unslopRule}

              Last audit:
              {lastAudit}|]
        )
