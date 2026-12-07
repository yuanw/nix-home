-- |
-- Module      : PStack.Evidence
-- Description : Program-authored shell receipts for pstack workflows.
--
-- Every 'command' party runs directly without a shell unless explicitly
-- wrapping an operator-supplied repro command (@sh -c@). Receipts are bytes
-- the models did not author.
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

import Agentic (Party, Text, command)
import qualified Data.Text as T

-- | Convert a user-supplied @scope@ input into @git diff@ positional args.
-- Empty scope defaults to @HEAD@ (staged + unstaged working-tree diff).
diffArgs :: Text -> [Text]
diffArgs scope
  | T.null (T.strip scope) = ["HEAD"]
  | otherwise = T.words (T.strip scope)

gitDiff :: Text -> Party
gitDiff scope = command "git-diff" "git" (["diff", "--no-ext-diff", "--no-color"] <> diffArgs scope)

gitDiffNames :: Text -> Party
gitDiffNames scope =
  command "git-diff-names" "git" (["diff", "--name-only"] <> diffArgs scope)

gitStatus :: Party
gitStatus = command "git-status" "git" ["status", "--porcelain"]

gitLogRecent :: Party
gitLogRecent = command "git-log" "git" ["log", "--oneline", "-n", "15"]

-- | Run an operator-supplied reproduction command, capturing stdout/stderr and
-- exit code in one text receipt (always exits 0 so a failing repro is captured
-- verbatim as evidence rather than aborting the workflow).
reproCommand :: Text -> Party
reproCommand cmd =
  let body =
        if T.null (T.strip cmd)
          then "echo 'NO_REPRO_COMMAND_SUPPLIED'; exit 0"
          else T.strip cmd <> " 2>&1; printf '\\nEXIT_CODE=%d\\n' $?"
   in command "repro-cmd" "sh" ["-c", body]

verifyLedgerPath :: Text
verifyLedgerPath = "/tmp/pstack-interrogate-verify.txt"

readVerifyLedger :: Party
readVerifyLedger =
  command
    "read-verify-ledger"
    "sh"
    [ "-c",
      "if [ -f "
        <> verifyLedgerPath
        <> " ]; then cat "
        <> verifyLedgerPath
        <> "; rm -f "
        <> verifyLedgerPath
        <> "; else echo 'NO_VERIFICATION_LEDGER_WRITTEN'; fi"
    ]
