-- |
-- Module      : PStack.Registry
-- Description : Catalogue of pstack workflows served by @pstack-wf@.
{-# LANGUAGE OverloadedStrings #-}

module PStack.Registry (pstackCatalogue) where

import Catalogue (Entry (..))
import PStack.BugFix (bugFix, bugFixDoc)
import PStack.Interrogate (interrogate, interrogateDoc)
import PStack.NoComments (noComments, noCommentsDoc)

pstackCatalogue :: [Entry]
pstackCatalogue =
  [ Entry "interrogate" interrogateDoc "[scope] | [intent]" interrogate,
    Entry "no-comments" noCommentsDoc "[git diff scope]" noComments,
    Entry "bug-fix" bugFixDoc "symptom [| repro cmd [| scope]]" bugFix
  ]
