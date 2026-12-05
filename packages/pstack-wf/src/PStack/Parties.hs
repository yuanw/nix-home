-- |
-- Module      : PStack.Parties
-- Description : Symbolic model pins and standing parties for pstack workflows.
--
-- Profile names match the single-rung profile set already declared in
-- @modules/coding-agents/agent-cat/default.nix@ (@opus@, @fable@,
-- @gemini-3.1-pro-preview@, @gpt-5.5-pro@), so every persona (@dgx-spark@,
-- @stub@, @openrouter@, @hybrid@, @cursor@) routes pstack workflows without
-- extra YAML boilerplate.
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module PStack.Parties
  ( -- * Symbolic profile names
    opus,
    fable,
    gemini,
    gpt5Pro,

    -- * Role ladders
    codeRole,
    judgeRole,
    panelFable,
    panelOpus,
    panelGemini,

    -- * Standing parties
    owner,
  )
where

import Agentic.Workflow
  ( Party,
    PartyK (IsModel, IsPerson),
    fallingBackTo,
    person,
    servedBy,
  )
import Data.Text (Text)

opus :: Text
opus = "opus"

fable :: Text
fable = "fable"

gemini :: Text
gemini = "gemini-3.1-pro-preview"

gpt5Pro :: Text
gpt5Pro = "gpt-5.5-pro"

-- | Primary code / implementation role (pstack default: Opus, fallback GPT/Fable).
codeRole :: Party 'IsModel -> Party 'IsModel
codeRole p = p `servedBy` opus `fallingBackTo` gpt5Pro `fallingBackTo` fable

-- | Judgment, architecture, and prose synthesis role.
-- Shares opus's single canonical fallback chain (agent-cat requires one chain
-- per primary model across a program).
judgeRole :: Party 'IsModel -> Party 'IsModel
judgeRole = codeRole

-- | Diverse review panel seat 1 (pstack default: Fable).
panelFable :: Party 'IsModel -> Party 'IsModel
panelFable p = p `servedBy` fable `fallingBackTo` gemini `fallingBackTo` opus

-- | Diverse review panel seat 2 (pstack default: Opus).
panelOpus :: Party 'IsModel -> Party 'IsModel
panelOpus = codeRole

-- | Diverse review panel seat 3 (pstack default: Gemini).
panelGemini :: Party 'IsModel -> Party 'IsModel
panelGemini p = p `servedBy` gemini `fallingBackTo` gpt5Pro `fallingBackTo` opus

-- | Human operator for irreversible or interactive approval gates.
owner :: Party 'IsPerson
owner = person "owner"
