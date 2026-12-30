{-# LANGUAGE OverloadedStrings #-}

module Server.Util (evalSMTProofs) where

import Control.Monad.IO.Class (MonadIO (..))
import qualified Data.Text as Text
import GCL.SMT.Proof (evaluateAsString)
import GCL.WP.Types (PO (..))
import GHC.Clock (getMonotonicTimeNSec)
import Language.LSP.Server (getConfig)
import Server.Config (Config (..))
import Server.FileState (FileState (..))
import Server.Monad (ServerM, logText)
import Syntax.Typed.Reduce4 (reduceAll)

evalSMTProofs :: FileState -> ServerM FileState
evalSMTProofs fs = do
  config <- getConfig
  logText "Load: start evaluating proof obligations in SMT prover"
  started <- liftIO getMonotonicTimeNSec
  -- All proof obligations share one time budget and configuration snapshot.
  let deadline = toInteger started + smtTimeoutMs config * 1000000
  let defnEnv = fsDefinitions fs
  let reduce = reduceAll (smtReductionLimit config) defnEnv
  let reducedGlobalProps = map (either id id . reduce) (fsGlobalProps fs)
  po <-
    mapM
      ( \po -> do
          -- Display reductions must not affect the starting point for SMT.
          let reducedPred = reduce (poPred po)
          now <- liftIO getMonotonicTimeNSec
          let remainingMs = (deadline - toInteger now) `div` 1000000
          smtResult <- liftIO $ evaluateAsString remainingMs reducedGlobalProps reducedPred
          return $ po {poSMTResult = Text.pack smtResult}
      )
      (fsProofObligations fs)
  logText "Load: evaluated all proof obligations in SMT prover"
  return $ fs {fsProofObligations = po}
