-- |
-- Module      : PStack.Registry
-- Description : Registry of pstack workflows served by @pstack-wf@.
{-# LANGUAGE OverloadedStrings #-}

module PStack.Registry (registry) where

import Agentic.Cli (Registry (..), Row (..))
import Agentic.Workflow (Example (Needs))
import PStack.BugFix (bugFixDoc, bugFixHelp, bugFixProgram, bugFixScript)
import PStack.Interrogate (interrogateDoc, interrogateHelp, interrogateProgram, interrogateScript)
import PStack.NoComments (noCommentsDoc, noCommentsHelp, noCommentsProgram, noCommentsScript)

registry :: Registry
registry =
  Registry
    { regBinary = "pstack-wf",
      regNoun = "pstack workflow",
      regBanner = "list, plan, price and run pstack engineering workflows",
      regRows =
        [ ("interrogate", Row (Needs interrogateProgram) interrogateDoc interrogateHelp interrogateScript []),
          ("no-comments", Row (Needs noCommentsProgram) noCommentsDoc noCommentsHelp noCommentsScript []),
          ("bug-fix", Row (Needs bugFixProgram) bugFixDoc bugFixHelp bugFixScript [])
        ]
    }
