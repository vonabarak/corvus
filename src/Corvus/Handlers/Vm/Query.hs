{-# LANGUAGE OverloadedStrings #-}

module Corvus.Handlers.Vm.Query
  ( handleVmList
  , handleVmShow
  , listVms
  , getVmDetails
  , resolveGuestAgentState
  )
where

import Control.Concurrent.STM (readTVarIO)
import Control.Monad.IO.Class (liftIO)
import Corvus.Handlers.Disk.Db (diskImageNodeFilePathFor)
import Corvus.Model hiding (DriveFormat, VmStatus)
import qualified Corvus.Model as M
import Corvus.Protocol
import Corvus.Qemu (getGuestAgentSocket, getMonitorSocket, getSerialSocket)
import Corvus.Types
import Data.Int (Int64)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Database.Persist
import Database.Persist.Sql (SqlPersistT, runSqlPool)
import GHC.Clock (getMonotonicTime)
import System.FilePath ((</>))

handleVmList :: ServerState -> IO Response
handleVmList state = do
  vms <- runSqlPool (listVms state) (ssDbPool state)
  pure $ RespVmList vms

-- | Handle VM show command
handleVmShow :: ServerState -> Int64 -> IO Response
handleVmShow state vmId = do
  result <- runSqlPool (getVmDetails state vmId) (ssDbPool state)
  case result of
    Nothing -> pure RespVmNotFound
    Just details -> pure $ RespVmDetails details

listVms :: ServerState -> SqlPersistT IO [VmInfo]
listVms state = do
  observations <- liftIO $ readTVarIO (ssGuestAgentObservations state)
  now <- liftIO getMonotonicTime
  vms <- selectList [] [Asc M.VmName]
  -- Bulk-fetch the nodes so we can stamp the display name on each
  -- VM row without an N+1 of single-row gets. Empty fallback for
  -- a (rare) Vm whose Node row has been deleted under it.
  nodes <- selectList [] []
  let nameOf = Map.fromList [(entityKey n, M.nodeName (entityVal n)) | n <- nodes]
  pure $ map (toVmInfo (resolveGuestAgentState now observations) nameOf) vms
  where
    toVmInfo agentState nameOf (Entity key vm) =
      VmInfo
        { viId = fromSqlKey key
        , viName = vmName vm
        , viNode =
            NamedRef
              { nrId = fromSqlKey (vmNodeId vm)
              , nrName = Map.findWithDefault "(deleted)" (vmNodeId vm) nameOf
              }
        , viStatus = vmStatus vm
        , viCpuCount = vmCpuCount vm
        , viRam = vmRam vm
        , viHeadless = vmHeadless vm
        , viGuestAgent = vmGuestAgent vm
        , viStartupTimeoutSec = vmStartupTimeoutSec vm
        , viTpm = vmTpm vm
        , viCloudInit = vmCloudInit vm
        , viGuestAgentState = agentState key vm
        , viHealthcheck = vmHealthcheck vm
        , viAutostart = vmAutostart vm
        , viRebootQuirk = vmRebootQuirk vm
        , viCpuModel = vmCpuModel vm
        , viGraphicsAdapter = vmGraphicsAdapter vm
        , viVsock = vmVsock vm
        , viBalloon = vmBalloon vm
        , viRng = vmRng vm
        }

-- | Get full VM details. Re-exported so 'Corvus.Handlers.Build' can
-- read the bake VM and expose its identity to provisioner shell steps
-- (see @CORVUS_BAKEVM*@ environment variables).
getVmDetails :: ServerState -> Int64 -> SqlPersistT IO (Maybe VmDetails)
getVmDetails state vmId = do
  let config = ssQemuConfig state
  let key = toSqlKey vmId :: VmId
  mVm <- get key
  case mVm of
    Nothing -> pure Nothing
    Just vm -> do
      observations <- liftIO $ readTVarIO (ssGuestAgentObservations state)
      now <- liftIO getMonotonicTime
      drives <- selectList [M.DriveVmId ==. key] [Asc M.DriveId]
      netIfs <- selectList [M.NetworkInterfaceVmId ==. key] []
      audioDevices <- selectList [M.AudioDeviceVmId ==. key] [Asc M.AudioDeviceId]
      -- Look up the node name for display. Sentinel on a missing
      -- row (race against a node delete) matches 'listVms'.
      mNode <- get (vmNodeId vm)
      let nodeName' = maybe "(deleted)" M.nodeName mNode
          -- VM's node basePath is used to absolutise relative
          -- DiskImageNode paths for the user-facing 'DriveInfo'
          -- — same convention as 'handleDiskShow' (drives lie on
          -- the VM's node, so anchor against its basePath, not
          -- the daemon's).
          vmNodeBasePath = maybe "" (T.unpack . M.nodeBasePath) mNode
      -- Get socket paths
      monitorSock <- liftIO $ getMonitorSocket config vmId
      serialSock <- liftIO $ getSerialSocket config vmId
      guestAgentSock <- liftIO $ getGuestAgentSocket config vmId
      -- Build drive info by fetching disk images
      driveInfos <- mapM (toDriveInfo (vmNodeId vm) vmNodeBasePath) drives
      -- Build NIC info by resolving each NIC's network reference
      netIfInfos <- mapM toNetIfInfo netIfs
      -- Get custom cloud-init config if present
      mCiConfig <- getBy (M.UniqueCloudInitVm key)
      let ciInfo =
            fmap
              ( \(Entity _ ci) ->
                  CloudInitInfo
                    { ciiUserData = cloudInitUserData ci
                    , ciiNetworkConfig = cloudInitNetworkConfig ci
                    , ciiInjectSshKeys = cloudInitInjectSshKeys ci
                    }
              )
              mCiConfig
      pure $
        Just
          VmDetails
            { vdId = vmId
            , vdName = vmName vm
            , vdNode = NamedRef {nrId = fromSqlKey (vmNodeId vm), nrName = nodeName'}
            , vdCreatedAt = vmCreatedAt vm
            , vdStatus = vmStatus vm
            , vdCpuCount = vmCpuCount vm
            , vdRam = vmRam vm
            , vdDescription = vmDescription vm
            , vdDrives = driveInfos
            , vdNetIfs = netIfInfos
            , vdAudioDevices =
                [ AudioDeviceInfo (fromSqlKey audioId) (M.audioDeviceBackend audioDevice) (M.audioDeviceModel audioDevice) (M.audioDeviceOptions audioDevice)
                | Entity audioId audioDevice <- audioDevices
                ]
            , vdHeadless = vmHeadless vm
            , vdMonitorSocket = T.pack monitorSock
            , vdSpicePort = vmSpicePort vm
            , vdVsockCid = vmVsockCid vm
            , vdVsock = vmVsock vm
            , vdBalloon = vmBalloon vm
            , vdRng = vmRng vm
            , vdSerialSocket = T.pack serialSock
            , vdGuestAgentSocket = T.pack guestAgentSock
            , vdGuestAgent = vmGuestAgent vm
            , vdStartupTimeoutSec = vmStartupTimeoutSec vm
            , vdTpm = vmTpm vm
            , vdCloudInit = vmCloudInit vm
            , vdCloudInitConfig = ciInfo
            , vdGuestAgentState = resolveGuestAgentState now observations key vm
            , vdHealthcheck = vmHealthcheck vm
            , vdAutostart = vmAutostart vm
            , vdErrorMessage = vmErrorMessage vm
            , vdLastErrorAt = vmLastErrorAt vm
            , vdRebootQuirk = vmRebootQuirk vm
            , vdCpuModel = vmCpuModel vm
            , vdGraphicsAdapter = vmGraphicsAdapter vm
            , vdStats = Corvus.Protocol.zeroVmStats
            }
  where
    -- \^ Daemon handlers don't fill vdStats; the RPC layer
    -- looks up the latest sample from 'ssVmStatsRing' and
    -- threads it into 'toCapnpVmDetails' separately.

    toDriveInfo vmNode vmNodeBasePath (Entity driveKey drive) = do
      case driveDiskImageId drive of
        -- Ejected media drive: the tray is empty and no 'DiskImage'
        -- is attached.
        Nothing ->
          pure
            DriveInfo
              { diId = fromSqlKey driveKey
              , diDiskImage = Nothing
              , diInterface = driveInterface drive
              , diFilePath = T.empty
              , diFormat = FormatRaw
              , diMedia = driveMedia drive
              , diReadOnly = driveReadOnly drive
              , diCacheType = driveCacheType drive
              , diDiscard = driveDiscard drive
              }
        Just diskImageKey -> do
          mDiskImage <- get diskImageKey
          case mDiskImage of
            Nothing ->
              pure
                DriveInfo
                  { diId = fromSqlKey driveKey
                  , diDiskImage =
                      Just (NamedRef {nrId = fromSqlKey diskImageKey, nrName = "(deleted)"})
                  , diInterface = driveInterface drive
                  , diFilePath = "(deleted)"
                  , diFormat = FormatRaw
                  , diMedia = driveMedia drive
                  , diReadOnly = driveReadOnly drive
                  , diCacheType = driveCacheType drive
                  , diDiscard = driveDiscard drive
                  }
            Just diskImage -> do
              -- Resolve the file path from the DiskImageNode row for
              -- the VM's node — single-node deployments produce exactly
              -- one row, multi-node deployments resolve to the path on
              -- the VM's host. Stored form is relative-to-basePath
              -- (or absolute when registered outside basePath); we
              -- absolutise here against the VM's node basePath so the
              -- DTO matches what 'disks.show()' returns. Missing row
              -- yields the empty string, which the CLI renders as
              -- "(not present)".
              mPath <- diskImageNodeFilePathFor diskImageKey vmNode
              let absPath = case mPath of
                    Nothing -> T.empty
                    Just stored ->
                      let raw = T.unpack stored
                       in if "/" `isPrefixOf` raw
                            then stored
                            else T.pack (vmNodeBasePath </> raw)
              pure
                DriveInfo
                  { diId = fromSqlKey driveKey
                  , diDiskImage =
                      Just
                        ( NamedRef
                            { nrId = fromSqlKey diskImageKey
                            , nrName = diskImageName diskImage
                            }
                        )
                  , diInterface = driveInterface drive
                  , diFilePath = absPath
                  , diFormat = diskImageFormat diskImage
                  , diMedia = driveMedia drive
                  , diReadOnly = driveReadOnly drive
                  , diCacheType = driveCacheType drive
                  , diDiscard = driveDiscard drive
                  }
    toNetIfInfo (Entity netIfKey netIf) = do
      networkRef <- case networkInterfaceNetworkId netIf of
        Nothing -> pure Nothing
        Just nwKey -> do
          mNw <- get nwKey
          pure $
            fmap
              (\nw -> NamedRef {nrId = fromSqlKey nwKey, nrName = networkName nw})
              mNw
      pure
        NetIfInfo
          { niId = fromSqlKey netIfKey
          , niType = networkInterfaceInterfaceType netIf
          , niModel = networkInterfaceModel netIf
          , niHostDevice = networkInterfaceHostDevice netIf
          , niMacAddress = networkInterfaceMacAddress netIf
          , niNetwork = networkRef
          , niGuestIpAddresses = networkInterfaceGuestIpAddresses netIf
          , niIpAddress = networkInterfaceIpAddress netIf
          }

-- | Resolve QGA status for the current runtime from recent observations.
resolveGuestAgentState
  :: Double
  -> Map.Map (M.VmId, M.NodeId, Int64, Maybe Int64) (Int64, Double, GuestAgentState)
  -> M.VmId
  -> M.Vm
  -> GuestAgentState
resolveGuestAgentState now observations key vm
  | not (vmGuestAgent vm) = QgaDisabled
  | vmStatus vm /= M.VmRunning = QgaInactive
  | Just (_, received, outcome) <- Map.lookup (key, vmNodeId vm, vmLifecycleRevision vm, vmRuntimeGeneration vm) observations
  , now - received < 30 =
      outcome
  | otherwise = QgaUnknown
