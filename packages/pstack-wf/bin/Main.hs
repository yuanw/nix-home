-- | @pstack-wf@ — list, plan, price, and run pstack workflows on agent-cat.
--
-- Two lines over "Agentic.Cli", mirroring @wf@ in @agent-workflows@.
module Main (main) where

import Agentic.Cli (cliMain)
import PStack.Registry (registry)

main :: IO ()
main = cliMain registry
