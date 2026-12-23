{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Unit coverage for the 'applyNodeStats' automatic maintenance gate.
--
-- A nodeagent reports its baked git-short-hash as
-- 'NodeStats.agentVersion'. The daemon compares it to its own
-- 'NS.agentVersion'; on mismatch the node is flipped to
-- 'NodeMaintenance' so the scheduler skips it but live state
-- survives. The historical implementation re-fired that flip on
-- every push (~10 s), so an operator's manual
-- @crv node set-state <NODE> online@ silently reverted on the
-- next snapshot.
--
-- The fix in 'applyNodeStats' captures the previously-stored
-- agent version BEFORE the update and only calls
-- 'refuseMismatchedAgent' on a transition — i.e. when the new
-- snapshot's version differs from the one already on the row.
-- That way a manual flip-back is sticky against repeated
-- pushes from the same agent build, but a genuine agent rebuild
-- (different hash, still mismatched) still triggers a fresh
-- automatic maintenance so operators don't miss the warning.
module Corvus.VmStatusSinkSpec (spec) where

import qualified Capnp as C
import qualified Capnp.Gen.Nodeagent as CGNA
import qualified Capnp.Gen.Vm as CGVM
import Control.Concurrent.STM (readTVarIO)
import Corvus.Handlers.Vm.Query (resolveGuestAgentState)
import Corvus.Handlers.VmStatusSink (applyNodeStats, newDaemonVmStatusSink)
import qualified Corvus.Model as M
import qualified Corvus.Node.NodeStats as NS
import Corvus.Node.StatusFreshness (newStatusFreshness)
import Corvus.Protocol.Vm (GuestAgentState (..))
import Corvus.Types (ServerState (ssGuestAgentObservations))
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Database.Persist (get, getJust, update, (=.))
import Database.Persist.Sql (toSqlKey)
import GHC.Clock (getMonotonicTime)
import Supervisors (withSupervisor)
import Test.DSL.Core (getDbPool, getTempDir, runDb)
import Test.Prelude

-- | Minimal 'NodeStats' carrying only an 'agentVersion'. Every
-- other field is left at its numeric/text default; the daemon's
-- 'applyNodeStats' treats those as "no observation" via the
-- 'maybeIfNonZero' / 'maybeText' helpers, so the resulting DB
-- write touches only the agent-version + healthcheck columns.
statsWithVersion :: T.Text -> C.Parsed CGNA.NodeStats
statsWithVersion ver =
  CGNA.NodeStats
    { CGNA.cpuCount = 0
    , CGNA.ramTotal = 0
    , CGNA.ramFree = 0
    , CGNA.storageBytesTotal = 0
    , CGNA.storageBytesFree = 0
    , CGNA.loadAvg1 = 0
    , CGNA.loadAvg5 = 0
    , CGNA.loadAvg15 = 0
    , CGNA.kernelRelease = T.empty
    , CGNA.agentVersion = ver
    }

-- | The default-seeded test node lives at id=1 (see
-- 'Test.Database.insertDefaultTestNode').
testNodeId :: M.NodeId
testNodeId = toSqlKey 1

mkState :: TestM ServerState
mkState = do
  pool <- getDbPool
  tmp <- getTempDir
  liftIO $ createTestServerState pool tmp

-- | Read the seeded node's admin state + stored agent version.
readNodeState :: TestM (M.NodeAdminState, Maybe T.Text)
readNodeState = do
  mNode <- runDb $ get testNodeId
  case mNode of
    Nothing -> liftIO $ fail "seeded test node disappeared"
    Just n -> pure (M.nodeAdminState n, M.nodeAgentVersion n)

setNodeOnline :: TestM ()
setNodeOnline =
  runDb $ update testNodeId [M.NodeAdminState =. M.NodeOnline]

callApply :: ServerState -> T.Text -> Int64 -> TestM ()
callApply state ver tick =
  liftIO $ applyNodeStats state testNodeId (statsWithVersion ver) tick

spec :: Spec
spec = sequential $ withTestDb $ do
  describe "VM lifecycle ownership" $ do
    testCase "leaves an intentional QEMU exit to the stop operation" $ do
      vmId <- insertVm "stopping-push" VmStopping
      let key = toSqlKey vmId :: M.VmId
      runDb $ update key [M.VmRuntimeGeneration =. Just 7, M.VmSpicePort =. Just 5901]
      observed <- runDb $ get key
      state <- mkState
      case observed of
        Nothing -> liftIO $ expectationFailure "VM disappeared"
        Just vm -> liftIO $ withSupervisor $ \sup -> do
          freshness <- newStatusFreshness (pure 0)
          sink <- C.export @CGNA.VmStatusSink sup (newDaemonVmStatusSink state testNodeId freshness)
          let stats = CGVM.VmStats 0 0 0 100 0 0 0 [] []
              entry =
                CGNA.VmStatusEntry
                  { CGNA.vmId = vmId
                  , CGNA.state = CGNA.VmAgentState'errored
                  , CGNA.qemuPid = 0
                  , CGNA.lastExitCode = 143
                  , CGNA.guestAgentOk = False
                  , CGNA.lastPingMillis = 0
                  , CGNA.netIfs = []
                  , CGNA.stats = stats
                  , CGNA.lifecycleRevision = M.vmLifecycleRevision vm
                  , CGNA.runtimeGeneration = 7
                  , CGNA.guestAgentDeferred = False
                  , CGNA.guestAgentBusy = False
                  , CGNA.guestAgentMessage = ""
                  , CGNA.netIfsValid = True
                  , CGNA.startupError = ""
                  }
              snapshot = CGNA.VmStatusSnapshot 0 [entry] (statsWithVersion NS.agentVersion)
          _ <- C.callP #onSnapshot CGNA.VmStatusSink'onSnapshot'params {CGNA.snapshot = snapshot} sink >>= C.waitPipeline
          pure ()
      current <- runDb $ get key
      liftIO $ do
        fmap M.vmStatus current `shouldBe` Just VmStopping
        fmap M.vmSpicePort current `shouldBe` Just (Just 5901)

  describe "deferred and stale guest health" $ do
    testCase "busy and failed probes preserve health and only affect the current runtime" $ do
      vmId <- insertRunningVmWithGuestAgent "busy-health"
      let key = toSqlKey vmId :: M.VmId
      lastSuccess <- liftIO getCurrentTime
      runDb $ update key [M.VmRuntimeGeneration =. Just 7, M.VmHealthcheck =. Just lastSuccess]
      vm <- runDb $ getJust key
      state <- mkState
      liftIO $ withSupervisor $ \sup -> do
        freshness <- newStatusFreshness (pure 0)
        sink <- C.export @CGNA.VmStatusSink sup (newDaemonVmStatusSink state testNodeId freshness)
        let entry =
              CGNA.VmStatusEntry
                { CGNA.vmId = vmId
                , CGNA.state = CGNA.VmAgentState'running
                , CGNA.qemuPid = 123
                , CGNA.lastExitCode = 0
                , CGNA.guestAgentOk = True
                , CGNA.lastPingMillis = 1000
                , CGNA.netIfs = []
                , CGNA.stats = CGVM.VmStats 0 0 0 100 0 0 0 [] []
                , CGNA.lifecycleRevision = M.vmLifecycleRevision vm
                , CGNA.runtimeGeneration = 7
                , CGNA.guestAgentDeferred = True
                , CGNA.guestAgentBusy = True
                , CGNA.guestAgentMessage = "health probe deferred: connection busy"
                , CGNA.netIfsValid = False
                , CGNA.startupError = ""
                }
            send tick e =
              C.callP
                #onSnapshot
                CGNA.VmStatusSink'onSnapshot'params
                  { CGNA.snapshot = CGNA.VmStatusSnapshot tick [e] (statsWithVersion NS.agentVersion)
                  }
                sink
                >>= C.waitPipeline
        let check expected = do
              observations <- readTVarIO (ssGuestAgentObservations state)
              now <- getMonotonicTime
              resolveGuestAgentState now observations key vm `shouldBe` expected
              resolveGuestAgentState (now + 31) observations key vm `shouldBe` QgaUnknown
              resolveGuestAgentState now observations key (vm {M.vmRuntimeGeneration = Just 8}) `shouldBe` QgaUnknown
        _ <- send 3 entry
        check QgaBusy
        let failed = entry {CGNA.guestAgentBusy = False, CGNA.guestAgentDeferred = False, CGNA.guestAgentOk = False}
        _ <- send 2 failed
        check QgaBusy
        _ <- send 4 failed
        check QgaUnreachable
      current <- runDb $ get key
      liftIO $ do
        fmap M.vmStatus current `shouldBe` Just VmRunning
        fmap M.vmHealthcheck current `shouldBe` Just (M.vmHealthcheck vm)

    testCase "a successful ping from an old generation cannot promote the current VM" $ do
      vmId <- insertVm "stale-health" VmStarting
      let key = toSqlKey vmId :: M.VmId
      runDb $ update key [M.VmRuntimeGeneration =. Just 8]
      vm <- runDb $ getJust key
      state <- mkState
      liftIO $ withSupervisor $ \sup -> do
        freshness <- newStatusFreshness (pure 0)
        sink <- C.export @CGNA.VmStatusSink sup (newDaemonVmStatusSink state testNodeId freshness)
        let entry =
              CGNA.VmStatusEntry
                vmId
                CGNA.VmAgentState'running
                123
                0
                True
                1000
                []
                (CGVM.VmStats 0 0 0 100 0 0 0 [] [])
                (M.vmLifecycleRevision vm)
                7
                ""
                False
                ""
                True
                False
        _ <-
          C.callP
            #onSnapshot
            CGNA.VmStatusSink'onSnapshot'params
              { CGNA.snapshot = CGNA.VmStatusSnapshot 0 [entry] (statsWithVersion NS.agentVersion)
              }
            sink
            >>= C.waitPipeline
        pure ()
      current <- runDb $ get key
      liftIO $ do
        fmap M.vmStatus current `shouldBe` Just VmStarting
        fmap M.vmHealthcheck current `shouldBe` Just (M.vmHealthcheck vm)

  describe "applyNodeStats version-mismatch automatic maintenance" $ do
    testCase "first mismatched push flips an online node to maintenance" $ do
      state <- mkState
      let badVer = "wrong-hash"
      callApply state badVer 1000
      (adminState, storedVer) <- readNodeState
      liftIO $ adminState `shouldBe` M.NodeMaintenance
      liftIO $ storedVer `shouldBe` Just badVer

    testCase
      "subsequent push from same agent build is sticky after operator flips online"
      $ do
        state <- mkState
        let badVer = "wrong-hash"
        -- 1. First push triggers automatic maintenance.
        callApply state badVer 1000
        (admin1, _) <- readNodeState
        liftIO $ admin1 `shouldBe` M.NodeMaintenance
        -- 2. Operator flips back to online (simulates
        --    'crv node set-state <NODE> online').
        setNodeOnline
        -- 3. Next push from the same agent build must NOT
        --    restore maintenance — this is the Fix 1 invariant.
        callApply state badVer 2000
        (admin2, _) <- readNodeState
        liftIO $ admin2 `shouldBe` M.NodeOnline

    testCase
      "a genuinely new mismatch (agent rebuilt to different hash) re-fires automatic maintenance"
      $ do
        state <- mkState
        callApply state "wrong-hash-v1" 1000
        setNodeOnline
        -- Different mismatched hash → fresh transition → fire.
        callApply state "wrong-hash-v2" 2000
        (adminState, storedVer) <- readNodeState
        liftIO $ adminState `shouldBe` M.NodeMaintenance
        liftIO $ storedVer `shouldBe` Just "wrong-hash-v2"

    testCase "a mismatched push cannot change an offline node" $ do
      state <- mkState
      runDb $ update testNodeId [M.NodeAdminState =. M.NodeOffline]
      callApply state "wrong-hash" 1000
      (adminState, _) <- readNodeState
      liftIO $ adminState `shouldBe` M.NodeOffline

    testCase "a matching agent version keeps the node online" $ do
      state <- mkState
      callApply state NS.agentVersion 1000
      (adminState, storedVer) <- readNodeState
      liftIO $ adminState `shouldBe` M.NodeOnline
      liftIO $ storedVer `shouldBe` Just NS.agentVersion
