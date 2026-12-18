{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Task-recording invariants in `Corvus.Action.runAction`.
--
-- Every mutating handler that goes through `runAction` records a
-- row in the `task` table — subsystem, entity name, command,
-- result, message. The tests below exercise that recording for
-- two representative shapes: a happy create that lands a single
-- Task row tagged `success`, and a failure (bad input) that
-- lands a Task row tagged `error`. Both shapes exist in the
-- production wire, so the unit test is enough to keep the
-- recording wiring honest.
module Corvus.TaskRecordingSpec (spec) where

import Control.Concurrent (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Concurrent.Async (poll, wait, withAsync)
import Control.Concurrent.STM (atomically)
import Control.Exception (finally, throwIO)
import Control.Monad (void)
import Corvus.Action (Action (..), TaskCancelledException (..), runAction, runActionAsSubtask)
import Corvus.Handlers.Vm (VmReset (..))
import Corvus.Handlers.Vm.Snapshot (VmSnapshotCreate (..), VmSnapshotDelete (..), VmSnapshotRollback (..))
import Corvus.OperationGuard
import qualified Corvus.TaskScope as Scope
import Corvus.Types (ServerState (ssDbPool, ssOperations, ssTasks))
import Data.Maybe (isNothing)
import qualified Data.Text as T
import Database.Persist (selectList)
import Database.Persist.Sql (fromSqlKey, runSqlPool)
import System.Timeout (timeout)
import Test.DSL.Core (runDb)
import Test.Prelude

-- | A minimal Action that always cancels, used to exercise the
-- cancellation finalize path in 'Corvus.Action.runAndFinalizeResult'
-- (a 'TaskCancelledException' — from a cooperative checkpoint or the
-- root cancellation watcher — must land the row as 'TaskCancelled',
-- not 'TaskError').
data CancelAction = CancelAction

instance Action CancelAction where
  actionSubsystem _ = SubSystem
  actionCommand _ = "cancel-test"
  actionExecute _ _ = throwIO TaskCancelledException

data ParentCancelAction = ParentCancelAction

instance Action ParentCancelAction where
  actionSubsystem _ = SubSystem
  actionCommand _ = "parent-cancel-test"
  actionExecute ctx _ = do
    _ <- runActionAsSubtask ctx CancelAction
    ioError (userError "parent continued after child cancellation")

data BlockedAction = BlockedAction [Int64] (MVar ()) (MVar ()) (IO ())

instance Action BlockedAction where
  actionSubsystem _ = SubSystem
  actionCommand _ = "blocked-test"
  actionVmDependencies _ (BlockedAction vms _ _ _) = pure vms
  actionExecute _ (BlockedAction _ ready release cleanup) =
    (putMVar ready () >> readMVar release >> pure RespOk) `finally` cleanup

newtype BlockedParent = BlockedParent BlockedAction

instance Action BlockedParent where
  actionSubsystem _ = SubSystem
  actionCommand _ = "blocked-parent-test"
  actionExecute ctx (BlockedParent child) = runActionAsSubtask ctx child

spec :: Spec
spec = sequential $ withTestDb $ do
  describe "runAction task recording" $ do
    testCase "a successful whenVmCreate writes one success-tagged Task row" $ do
      _ <- when_ $ whenVmCreate "tracked" 1 268435456 Nothing
      then_ $ do
        responseIs $ \case
          RespVmCreated _ -> True
          _ -> False
        taskCount 1
      mTask <- getLastTask
      liftIO $ case mTask of
        Just (Entity _ t) -> do
          taskSubsystem t `shouldBe` SubVm
          taskCommand t `shouldBe` "create"
          taskResult t `shouldBe` TaskSuccess
        Nothing -> fail "expected one Task row, found none"

    testCase "a failed whenVmCreate (duplicate name) writes an error-tagged Task row" $ do
      given $ do
        _ <- insertVm "dup" VmStopped
        pure ()
      _ <- when_ $ whenVmCreate "dup" 1 268435456 Nothing
      then_ $ responseIs $ \case
        RespError _ -> True
        _ -> False
      mTask <- getLastTask
      liftIO $ case mTask of
        Just (Entity _ t) -> do
          taskSubsystem t `shouldBe` SubVm
          taskCommand t `shouldBe` "create"
          taskResult t `shouldBe` TaskError
        Nothing -> fail "expected one Task row, found none"

    testCase "a refused VM delete is recorded as an error" $ do
      given $ do
        _ <- insertVm "running-delete" VmRunning
        pure ()
      _ <- when_ $ whenVmDelete 1
      then_ $ do
        responseIs (== RespVmMustBeStopped)
        vmExists 1
      mTask <- getLastTask
      liftIO $ case mTask of
        Just (Entity _ t) -> do
          taskSubsystem t `shouldBe` SubVm
          taskCommand t `shouldBe` "delete"
          taskResult t `shouldBe` TaskError
          taskMessage t `shouldBe` Just "VM must be stopped"
        Nothing -> fail "expected one Task row, found none"

    testCase "whenSshKeyCreate records under the ssh-key subsystem" $ do
      _ <- when_ $ whenSshKeyCreate "k" "ssh-ed25519 AAAA-k"
      then_ $ responseIs $ \case
        RespSshKeyCreated _ -> True
        _ -> False
      mTask <- getLastTask
      liftIO $ case mTask of
        Just (Entity _ t) -> do
          taskSubsystem t `shouldBe` SubSshKey
          taskCommand t `shouldBe` "create"
        Nothing -> fail "expected one Task row, found none"

    testCase "multiple actions land multiple Task rows in order" $ do
      _ <- when_ $ whenVmCreate "a" 1 268435456 Nothing
      _ <- when_ $ whenVmCreate "b" 1 268435456 Nothing
      _ <- when_ $ whenSshKeyCreate "k" "ssh-ed25519 AAAA-k"
      then_ $ taskCount 3

    testCase "runAction stamps clientName on the Task row" $ do
      -- The DSL's whenVmCreate runs through `runAction state "alice" …`,
      -- so the recorded row should carry "alice".
      _ <- when_ $ whenVmCreate "named-vm" 1 268435456 Nothing
      mTask <- getLastTask
      liftIO $ case mTask of
        Just (Entity _ t) -> taskClientName t `shouldBe` "alice"
        Nothing -> fail "expected one Task row, found none"

    testCase "a TaskCancelledException records a cancelled (not errored) Task row" $ do
      _ <- withState (\st -> runAction st "alice" CancelAction)
      mTask <- getLastTask
      liftIO $ case mTask of
        Just (Entity _ t) -> do
          taskCommand t `shouldBe` "cancel-test"
          taskResult t `shouldBe` TaskCancelled
        Nothing -> fail "expected one Task row, found none"

    testCase "VM snapshots declare their VM before any disk lookup" $ do
      _ <- withState $ \state -> do
        actionVmDependencies state (VmSnapshotCreate 42 "snap") `shouldReturn` [42]
        actionVmDependencies state (VmSnapshotRollback 42 "snap") `shouldReturn` [42]
        actionVmDependencies state (VmSnapshotDelete 42 "snap") `shouldReturn` [42]
        pure RespOk
      pure ()

    testCase "reset bypasses an active VM lease and cancels its owning task tree" $ do
      ident <- insertVm "reset-preempts" VmRunning
      _ <- withState $ \state -> do
        let registry = ssTasks state
            leases = [(ObjectId VmObject ident, ExclusiveAccess)]
        atomically $ Scope.declarePlannedTaskVms registry 999 [ident]
        withOperationLeases (ssOperations state) 1000000 "blocked guest exec" [] leases $ \_ -> do
          result <- timeout 1000000 $ runAction state "test" (VmReset ident)
          case result of
            Just (RespError err) -> err `shouldSatisfy` T.isInfixOf "nodeagent unavailable"
            other -> expectationFailure ("reset waited for an ordinary lease: " ++ show other)
          atomically (Scope.taskVms registry 999) `shouldReturn` ([ident], True)
          atomically (Scope.vmIsRecovering registry ident) `shouldReturn` True
        pure RespOk
      pure ()

    testCase "reset interrupts every blocked dependent task and waits for cleanup" $ do
      ident <- insertVm "reset-interrupts" VmRunning
      _ <- withState $ \state -> do
        let registry = ssTasks state
        firstReady <- newEmptyMVar
        secondReady <- newEmptyMVar
        unrelatedReady <- newEmptyMVar
        blocked <- newEmptyMVar
        unrelatedRelease <- newEmptyMVar
        cleaning <- newEmptyMVar
        finishCleanup <- newEmptyMVar
        let first = BlockedParent (BlockedAction [ident] firstReady blocked (putMVar cleaning () >> takeMVar finishCleanup))
            second = BlockedParent (BlockedAction [ident] secondReady blocked (pure ()))
            unrelated = BlockedAction [] unrelatedReady unrelatedRelease (pure ())
            releaseWaiters = do
              void $ tryPutMVar blocked ()
              void $ tryPutMVar finishCleanup ()
        withAsync (runAction state "first" first) $ \a ->
          withAsync (runAction state "second" second) $ \b ->
            withAsync (runAction state "unrelated" unrelated) $ \c -> flip finally releaseWaiters $ do
              let cancelled = RespError "Cancelled by operator"
              timeout 5000000 (mapM_ takeMVar [firstReady, secondReady, unrelatedReady]) `shouldReturn` Just ()
              reset <- timeout 5000000 $ runAction state "reset" (VmReset ident)
              case reset of
                Just (RespError err) -> err `shouldSatisfy` T.isInfixOf "nodeagent unavailable"
                other -> expectationFailure ("unexpected reset result: " ++ show other)
              timeout 5000000 (takeMVar cleaning) `shouldReturn` Just ()
              timeout 5000000 (wait b) `shouldReturn` Just cancelled
              fmap isNothing (poll c) `shouldReturn` True
              -- Simulate nodeagent drain while the first task still owns its scope.
              rows <- runSqlPool (selectList [] []) (ssDbPool state)
              case filter ((== "reset") . taskCommand . entityVal) rows of
                [Entity resetKey _] -> atomically $ Scope.confirmVmDrain registry (fromSqlKey resetKey) ident
                _ -> expectationFailure "expected one reset task"
              atomically (Scope.vmIsRecovering registry ident) `shouldReturn` True
              putMVar finishCleanup ()
              timeout 5000000 (wait a) `shouldReturn` Just cancelled
              atomically (Scope.vmIsRecovering registry ident) `shouldReturn` False
              putMVar unrelatedRelease ()
              timeout 5000000 (wait c) `shouldReturn` Just RespOk
        pure RespOk
      rows <- runDb (selectList [] [])
      liftIO $ length (filter ((== TaskCancelled) . taskResult . entityVal) rows) `shouldBe` 4

    testCase "nested cancellation unwinds and records both tasks as cancelled" $ do
      _ <- withState (\st -> runAction st "alice" ParentCancelAction)
      then_ $ taskCount 2
      rows <- runDb (selectList [] [])
      liftIO $ map (taskResult . entityVal) rows `shouldBe` [TaskCancelled, TaskCancelled]
