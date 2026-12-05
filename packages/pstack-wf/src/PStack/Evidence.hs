-- |
-- Module      : PStack.Evidence
-- Description : Program-authored shell receipts for pstack workflows.
--
-- Every @running@ party runs via @proc@ without a shell unless explicitly
-- wrapping an operator-supplied repro command (@sh -c@). Receipts are bytes
-- the models did not author.
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module PStack.Evidence
  ( diffArgs,
    gitDiff,
    gitDiffNames,
    gitStatus,
    gitLogRecent,
    reproCommand,
    verifyLedgerPath,
    readVerifyLedger,
  )
where

import Agentic.Workflow (Party, PartyK (IsTool), running, tool)
import Data.Text (Text)
import qualified Data.Text as T

-- | Convert a user-supplied @scope@ input into @git diff@ positional args.
-- Empty scope defaults to @HEAD@ (staged + unstaged working-tree diff).
diffArgs :: Text -> [Text]
diffArgs scope
  | T.null (T.strip scope) = ["HEAD"]
  | otherwise = T.words (T.strip scope)

gitDiff :: Text -> Party 'IsTool
gitDiff scope = tool "git-diff" `running` ("git", ["diff", "--no-ext-diff", "--no-color"] <> diffArgs scope)

gitDiffNames :: Text -> Party 'IsTool
gitDiffNames scope =
  tool "git-diff-names" `running` ("git", ["diff", "--name-only"] <> diffArgs scope)

gitStatus :: Party 'IsTool
gitStatus = tool "git-status" `running` ("git", ["status", "--porcelain"])

gitLogRecent :: Party 'IsTool
gitLogRecent = tool "git-log" `running` ("git", ["log", "--oneline", "-n", "15"])

-- | Run an operator-supplied reproduction command, capturing stdout/stderr and
-- exit code in one text receipt (always exits 0 so a failing repro is captured
-- verbatim as evidence rather than aborting the workflow).
reproCommand :: Text -> Party 'IsTool
reproCommand cmd =
  let body =
        if T.null (T.strip cmd)
          then "echo 'NO_REPRO_COMMAND_SUPPLIED'; exit 0"
          else T.strip cmd <> " 2>&1; printf '\\nEXIT_CODE=%d\\n' $?"
   in tool "repro-cmd" `running` ("sh", ["-c", body])

verifyLedgerPath :: Text
verifyLedgerPath = "/tmp/pstack-interrogate-verify.txt"

readVerifyLedger :: Party 'IsTool
readVerifyLedger =
  tool "read-verify-ledger"
    `running` ( "sh",
                [ "-c",
                  "if [ -f "
                    <> verifyLedgerPath
                    <> " ]; then cat "
                    <> verifyLedgerPath
                    <> "; rm -f "
                    <> verifyLedgerPath
                    <> "; else echo 'NO_VERIFICATION_LEDGER_WRITTEN'; fi"
                ]
              )
