{-# LANGUAGE OverloadedStrings #-}

-- | @pstack-wf@ — list the pstack workflow catalogue, or run one workflow as a
-- stream of JSON lines matching the @agent-cat@ 0.2 engine protocol.
module Main (main) where

import Agentic.Engine
import Agentic.Routing
import Catalogue (Entry (..))
import Control.Exception (SomeException, displayException, fromException, throwIO, try)
import Data.Aeson (object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson as A
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List (find)
import qualified Data.Text as T
import PStack.Registry (pstackCatalogue)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

runEntry :: Host -> Entry -> T.Text -> IO T.Text
runEntry host entry input = case entry of
  Entry {build = workflow} -> runWith host (workflow input)
  TierEntry {buildForPanel = workflow} -> do
    let (tier, question) = tierQuestion input
        require :: Either T.Text a -> IO a
        require = either (throwIO . Failure) pure
    if T.null question then throwIO (Failure ("Usage: /wf " <> name entry <> " " <> argument entry)) else pure ()
    emit host (object ["event" .= ("routing" :: T.Text), "tier" .= tierName tier])
    reply <- receive host >>= maybe (throwIO (Failure "Pi supplied no routing snapshot.")) pure
    let readReply = withObject "routing reply" $ \o -> do
          err <- o .:? "error"
          case err of
            Just message -> pure (Left message)
            Nothing -> Right <$> o .: "routing"
    routing <- either (throwIO . Failure . T.pack) require (parseEither readReply reply)
    panel <- require (selectPanel tier routing)
    runWithPanel panel host (workflow panel question) >>= require

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["list"] ->
      BL.putStrLn
        ( A.encode
            [ object
                ( ["name" .= name e, "summary" .= summary e, "argument" .= argument e]
                    ++ case e of
                      TierEntry {} -> ["multiline" .= True]
                      Entry {} -> []
                )
            | e <- pstackCatalogue
            ]
        )
    ("run" : n : rest) -> case find ((== T.pack n) . name) pstackCatalogue of
      Nothing -> hPutStrLn stderr ("pstack-wf: no workflow named " ++ n) >> exitFailure
      Just e -> do
        host <- stdioHost
        result <- try (runEntry host e (T.pack (unwords rest)))
        case result of
          Right r -> emit host (object ["event" .= ("done" :: T.Text), "result" .= r])
          Left err -> do
            let message = case fromException err of
                  Just (Failure m) -> m
                  Nothing -> T.pack (displayException (err :: SomeException))
            emit host (object ["event" .= ("failed" :: T.Text), "error" .= message])
            exitFailure
    _ -> hPutStrLn stderr "usage: pstack-wf list | pstack-wf run NAME [ARGUMENT]" >> exitFailure
