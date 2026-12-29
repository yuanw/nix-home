-- |
-- Module      : PStack.Parties
-- Description : Symbolic model pins and standing parties for pstack workflows.
{-# LANGUAGE OverloadedStrings #-}

module PStack.Parties
  ( -- * Symbolic model names
    opus,
    fable,
    gemini,
    gpt5Pro,

    -- * Role pins
    codeRole,
    judgeRole,
    panelFable,
    panelOpus,
    panelGemini,

    -- * Standing parties
    owner,
  )
where

import Agentic (Party, Text, person, servedBy)

opus :: Text
opus = "opus"

fable :: Text
fable = "fable"

gemini :: Text
gemini = "gemini-3.1-pro-preview"

gpt5Pro :: Text
gpt5Pro = "gpt-5.5-pro"

-- | Primary code / implementation role (pstack default: Opus).
codeRole :: Party -> Party
codeRole p = p `servedBy` opus

-- | Judgment, architecture, and prose synthesis role.
judgeRole :: Party -> Party
judgeRole = codeRole

-- | Diverse review panel seat 1 (pstack default: Fable).
panelFable :: Party -> Party
panelFable p = p `servedBy` fable

-- | Diverse review panel seat 2 (pstack default: Opus).
panelOpus :: Party -> Party
panelOpus = codeRole

-- | Diverse review panel seat 3 (pstack default: Gemini).
panelGemini :: Party -> Party
panelGemini p = p `servedBy` gemini

-- | Human operator for irreversible or interactive approval gates.
owner :: Party
owner = person "owner"
