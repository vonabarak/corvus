{-# LANGUAGE OverloadedStrings #-}

-- | Unit tests for daemon startup and graceful shutdown handlers.
module Corvus.StartupShutdownSpec (spec) where

import Corvus.Model
import qualified Corvus.Model as M
import Corvus.Server (handleGracefulShutdown, handleStartup)
import Data.Maybe (isJust)
import Data.Time (addUTCTime, getCurrentTime)
import Database.Persist
import Test.DSL.Core (getDbPool, getTempDir, runDb)
import Test.Prelude

spec :: Spec
spec = sequential $ withTestDb $ do
  describe "handleStartup" $ do
    testCase "marks stale running tasks as error" $ do
      -- Insert a task that was "running" when the daemon crashed
      given $ do
        now <- liftIO getCurrentTime
        _ <-
          runDb $
            insert
              Task
                { taskParent = Nothing
                , taskStartedAt = now
                , taskFinishedAt = Nothing
                , taskSubsystem = SubVm
                , taskEntityId = Just 1
                , taskEntityName = Just "stale-vm"
                , taskCommand = "start"
                , taskResult = TaskRunning
                , taskMessage = Nothing
                , taskClientName = "alice"
                }
        pure ()

      -- Run startup
      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleStartup state

      -- Verify the stale task was marked as error
      then_ $ do
        tasks <- runDb $ selectList [TaskCommand ==. "start", TaskResult ==. TaskError] []
        liftIO $ length tasks `shouldSatisfy` (>= 1)
        case tasks of
          (Entity _ t : _) -> liftIO $ taskMessage t `shouldBe` Just "Daemon restarted"
          _ -> pure ()

    testCase "keeps non-stopped VMs untouched on startup" $ do
      -- After Phase 3, corvus-nodeagent owns QEMU + virtiofsd
      -- subprocesses independently of the daemon. A daemon
      -- restart finds the VMs still running, so the DB rows'
      -- status / SPICE port should NOT be reset to error — the
      -- daemon's reconnect re-attaches to the live agent state
      -- and reconciles from there.
      given $ do
        _ <- insertVm "running-vm" VmRunning
        _ <- insertVm "starting-vm" VmStarting
        _ <- insertVm "paused-vm" VmPaused
        _ <- insertVm "stopped-vm" VmStopped
        pure ()

      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleStartup state

      then_ $ do
        -- Running, Starting, Paused VMs survived; statuses unchanged.
        running <- runDb $ selectList [M.VmStatus ==. VmRunning] []
        starting <- runDb $ selectList [M.VmStatus ==. VmStarting] []
        paused <- runDb $ selectList [M.VmStatus ==. VmPaused] []
        stopped <- runDb $ selectList [M.VmStatus ==. VmStopped] []
        liftIO $ length running `shouldBe` 1
        liftIO $ length starting `shouldBe` 1
        liftIO $ length paused `shouldBe` 1
        liftIO $ length stopped `shouldBe` 1
        -- Nothing was reset to VmError.
        errored <- runDb $ selectList [M.VmStatus ==. VmError] []
        liftIO $ length errored `shouldBe` 0

    testCase "keeps running network rows untouched on startup" $ do
      -- After Phase 4, the agent owns kernel state independently
      -- of the daemon process. A daemon restart finds the bridge /
      -- dnsmasq still alive, so the DB row's NetworkRunning flag
      -- should NOT be reset to False — the daemon's reconnect
      -- async re-applies idempotently from the surviving row.
      given $ do
        nwId <- insertNetwork "live-net" "10.0.0.0/24"
        runDb $ update (toSqlKey nwId :: NetworkId) [M.NetworkRunning =. True, M.NetworkDnsmasqPid =. Just 88882]
        pure ()

      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleStartup state

      then_ $ do
        networks <- runDb $ selectList ([] :: [Filter Network]) []
        case networks of
          (Entity _ nw : _) -> do
            liftIO $ networkRunning nw `shouldBe` True
            liftIO $ networkDnsmasqPid nw `shouldBe` Just 88882
          _ -> liftIO $ fail "No networks found"

    testCase "records startup task as success" $ do
      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleStartup state

      then_ $ do
        tasks <- runDb $ selectList [TaskCommand ==. "startup", TaskResult ==. TaskSuccess] []
        liftIO $ length tasks `shouldBe` 1
        case tasks of
          (Entity _ t : _) -> do
            liftIO $ taskSubsystem t `shouldBe` SubSystem
            liftIO $ isJust (taskFinishedAt t) `shouldBe` True
            liftIO $ taskClientName t `shouldBe` "system"
          _ -> pure ()

    testCase "preserves expired task history" $ do
      now <- liftIO getCurrentTime
      let task parent days command =
            let startedAt = addUTCTime (negate days * 86400) now
             in Task
                  { taskParent = parent
                  , taskStartedAt = startedAt
                  , taskFinishedAt = Just startedAt
                  , taskSubsystem = SubVm
                  , taskEntityId = Nothing
                  , taskEntityName = Nothing
                  , taskCommand = command
                  , taskResult = TaskSuccess
                  , taskMessage = Nothing
                  , taskClientName = "system"
                  }
      (expired, retained) <- runDb $ do
        root <- insert $ task Nothing 366 "expired-root"
        child <- insert $ task (Just root) 364 "newer-child"
        grandchild <- insert $ task (Just child) 0 "newer-grandchild"
        recentRoot <- insert $ task Nothing 364 "recent-root"
        -- A backwards wall-clock adjustment can make a subtask appear older.
        oldBranch <- insert $ task (Just recentRoot) 366 "expired-branch"
        branchChild <- insert $ task (Just oldBranch) 360 "branch-child"
        sibling <- insert $ task (Just recentRoot) 100 "recent-sibling"
        pure
          ( [root, child, grandchild, oldBranch, branchChild]
          , [(recentRoot, Nothing), (sibling, Just recentRoot)]
          )

      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      let checkHistory = do
            expiredTasks <- runDb $ mapM get expired
            kept <- runDb $ mapM (get . fst) retained
            liftIO $ map isJust expiredTasks `shouldBe` replicate (length expired) True
            liftIO $ map (fmap taskParent) kept `shouldBe` map (Just . snd) retained

      liftIO $ handleStartup state
      checkHistory
      liftIO $ handleStartup state
      checkHistory
      startups <- runDb $ selectList [TaskCommand ==. "startup"] []
      liftIO $ map (taskResult . entityVal) startups `shouldBe` [TaskSuccess, TaskSuccess]

  describe "handleGracefulShutdown" $ do
    testCase "marks running tasks as error" $ do
      given $ do
        now <- liftIO getCurrentTime
        _ <-
          runDb $
            insert
              Task
                { taskParent = Nothing
                , taskStartedAt = now
                , taskFinishedAt = Nothing
                , taskSubsystem = SubDisk
                , taskEntityId = Nothing
                , taskEntityName = Nothing
                , taskCommand = "import"
                , taskResult = TaskRunning
                , taskMessage = Nothing
                , taskClientName = "alice"
                }
        pure ()

      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleGracefulShutdown state

      then_ $ do
        tasks <- runDb $ selectList [TaskCommand ==. "import", TaskResult ==. TaskError] []
        liftIO $ length tasks `shouldBe` 1
        case tasks of
          (Entity _ t : _) -> liftIO $ taskMessage t `shouldBe` Just "Daemon shutting down"
          _ -> pure ()

    testCase "keeps running VM rows untouched on shutdown" $ do
      -- corvus-nodeagent owns QEMU + virtiofsd lifecycle.
      -- A daemon graceful shutdown leaves running VMs alone so
      -- they survive the daemon restart; the next 'handleStartup'
      -- reconnects to the agent and finds them still alive.
      given $ do
        _ <- insertVm "running-vm" VmRunning
        _ <- insertVm "starting-vm" VmStarting
        _ <- insertVm "paused-vm" VmPaused
        pure ()

      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleGracefulShutdown state

      then_ $ do
        running <- runDb $ selectList [M.VmStatus ==. VmRunning] []
        starting <- runDb $ selectList [M.VmStatus ==. VmStarting] []
        paused <- runDb $ selectList [M.VmStatus ==. VmPaused] []
        stopped <- runDb $ selectList [M.VmStatus ==. VmStopped] []
        liftIO $ length running `shouldBe` 1
        liftIO $ length starting `shouldBe` 1
        liftIO $ length paused `shouldBe` 1
        liftIO $ length stopped `shouldBe` 0

    testCase "records shutdown task as success" $ do
      pool <- getDbPool
      tempDir <- getTempDir
      state <- liftIO $ createTestServerState pool tempDir
      liftIO $ handleGracefulShutdown state

      then_ $ do
        tasks <- runDb $ selectList [TaskCommand ==. "shutdown", TaskResult ==. TaskSuccess] []
        liftIO $ length tasks `shouldBe` 1
        case tasks of
          (Entity _ t : _) -> do
            liftIO $ taskSubsystem t `shouldBe` SubSystem
            liftIO $ isJust (taskFinishedAt t) `shouldBe` True
            liftIO $ taskMessage t `shouldBe` Just "Shutdown complete"
          _ -> pure ()
