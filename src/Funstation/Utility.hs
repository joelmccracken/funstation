{-# LANGUAGE OverloadedStrings #-}

module Funstation.Utility (module Funstation.Utility) where

import Data.Text qualified as T
import Control.Monad.Catch (MonadMask, bracket)
import Control.Monad.IO.Class (MonadIO, liftIO)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitFailure, exitSuccess)

import Funstation.Types

-- | Set an environment variable for the duration, then restore prior state
withEnvVar :: (MonadIO m, MonadMask m) => String -> String -> m a -> m a
withEnvVar key value act =
  bracket acquire restore (const act)
  where
    acquire = liftIO $ do
      prior <- lookupEnv key
      setEnv key value
      pure prior
    restore = liftIO . maybe (unsetEnv key) (setEnv key)

-- | Unwrap the result of a WS run, reporting failures to the user and exiting.
-- A 'WSFailure' prints the error and exits with failure; a 'WSAborted' reports
-- the abort and exits successfully.
failLeft :: MonadIO m => Either WSError a -> m a
failLeft = either (liftIO . handleFail) pure
 where
  handleFail (WSFailure msg) = do
    putStrLn $ "fun: error: " <> T.unpack msg
    exitFailure
  handleFail WSAborted = do
    putStrLn "Run aborted."
    exitSuccess
