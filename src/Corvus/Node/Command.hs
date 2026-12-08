{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | QEMU command line generation.
--
-- Builds the complete QEMU argv the nodeagent feeds to
-- 'createProcess' from a wire-level 'Corvus.Node.VmSpec.VmSpec'
-- record. The daemon pre-resolves per-node disk paths and managed
-- TAP names before sending the spec, so this module touches
-- neither the DB nor netd.
module Corvus.Node.Command
  ( buildQemuCommandFromSpec
  )
where

import Corvus.Model (GraphicsAdapter (..))
import Corvus.Node.Runtime (shellQuotePath)
import qualified Corvus.Node.VmSpec as VS
import Corvus.Qemu.Config (QemuConfig (..))
import Data.List (intercalate)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Text as T
import System.FilePath ((</>))

--------------------------------------------------------------------------------
-- VM-abstraction command builder
--------------------------------------------------------------------------------

-- | Build the QEMU argv from a wire-level 'VS.VmSpec'. The
-- daemon resolved per-node disk paths and managed-NIC TAP names
-- before sending the spec, so the builder is pure: no DB lookups,
-- no netd calls.
--
-- The agent feeds the result straight to 'createProcess'.
buildQemuCommandFromSpec
  :: QemuConfig
  -> VS.VmSpec
  -> FilePath
  -- ^ monitor socket
  -> FilePath
  -- ^ QMP socket
  -> FilePath
  -- ^ serial socket
  -> FilePath
  -- ^ guest-agent socket
  -> FilePath
  -- ^ VM runtime dir (for virtiofsd chardev paths)
  -> FilePath
  -- ^ saved-state file path (used as @-incoming \"file:…\"@ when
  -- @vsLoadFromSavedState@ is set; ignored otherwise — pass any
  -- valid string for a cold boot)
  -> (FilePath, [String])
buildQemuCommandFromSpec QemuConfig {..} spec monitorSock qmpSock serialSock guestAgentSock vmRuntimeDir savedStateFile =
  ( qcQemuBinary
  , concatMap
      (filter (not . null))
      [ ["-name", T.unpack (VS.vsName spec) ++ ",process=corvus-vm-" ++ show (VS.vsVmId spec)]
      , ["-machine", "type=q35,accel=kvm"]
      , ["-cpu", T.unpack (VS.vsCpuModel spec)]
      , ["-enable-kvm"]
      , memoryArgs
      , ["-smp", show (VS.vsCpuCount spec)]
      , hotplugPortArgs
      , staticVirtioPortArgs
      , staticScsiPortArgs
      , scsiControllerArgs
      , vsockArgs
      , balloonArgs
      , rngArgs
      , guestAgentArgs
      , tpmArgs
      , displayArgs
      , concatMap audioArgsSpec (VS.vsAudioDevices spec)
      , monitorArgs
      , concatMap driveArgsSpec (VS.vsDrives spec)
      , if null (VS.vsNetIfs spec)
          then ["-nic", "none"]
          else concatMap netArgsSpec (zip [0 ..] (VS.vsNetIfs spec))
      , concatMap sharedDirArgsSpec (zip [0 ..] (VS.vsSharedDirs spec))
      , -- Prefer CD-ROM boot when one is attached; see the
        -- matching block in `buildCommandWithSockets`.
        if any (\d -> VS.vdsMedia d == "cdrom") (VS.vsDrives spec)
          then ["-boot", "order=dc"]
          else []
      , -- Reboot-quirk: make QEMU exit on guest-initiated
        -- reboot instead of resetting in place. The agent's
        -- reaper notices the exit and re-spawns QEMU
        -- transparently, so the guest sees a "reboot" but the
        -- firmware sees a cold boot — works around the OVMF
        -- second-boot hang (tianocore/edk2#12441).
        ["-no-reboot" | VS.vsRebootQuirk spec]
      , -- Resume from a previously-saved RAM image. QEMU starts
        -- in @postmigrate@ state once the migration stream is
        -- consumed; the agent's post-spawn coordinator issues
        -- QMP @cont@ once @query-migrate@ reports completion,
        -- then unlinks the state file. The @exec:zstdcat@ URI
        -- matches the @exec:zstd@ used by
        -- 'Corvus.Node.Qmp.qmpMigrate' on the save side — the
        -- state file is a zstd-compressed migration stream.
        if VS.vsLoadFromSavedState spec
          then ["-incoming", "exec:zstdcat " ++ shellQuotePath savedStateFile]
          else []
      , -- Start paused. The caller is responsible for issuing
        -- QMP @cont@ later (typically after a QMP
        -- @snapshot-load@ to restore vmstate from the qcow2).
        -- Mutually exclusive with @vsLoadFromSavedState@ above,
        -- which has its own pause/resume dance via @-incoming@.
        ["-S" | VS.vsStartPaused spec]
      ]
  )
  where
    memSize = show (fromMaybe (VS.vsRam spec) qcSharedMemSize) ++ "B"
    memoryArgs
      | null (VS.vsSharedDirs spec) = ["-m", show (VS.vsRam spec) ++ "B"]
      | otherwise =
          [ "-m"
          , show (VS.vsRam spec) ++ "B"
          , "-object"
          , "memory-backend-memfd,id=mem,size=" ++ memSize ++ ",share=on"
          , "-numa"
          , "node,memdev=mem"
          ]

    hotplugPortArgs =
      [ "-device"
      , "pcie-root-port,id=hotplug-rp,chassis=0,slot=0"
      , "-device"
      , "pcie-pci-bridge,id=hotplug,bus=hotplug-rp"
      ]

    -- Each boot-time virtio disk gets a native PCIe root port.  This
    -- gives the device a hot-unplug-capable bus without putting the
    -- boot disk behind a legacy PCI bridge, which some guest initramfs
    -- configurations cannot enumerate early enough to mount root.
    staticVirtioPortArgs =
      concatMap
        ( \(idx, d) ->
            [ "-device"
            , "pcie-root-port,id=virtio-rp-"
                ++ show (VS.vdsDriveId d)
                ++ ",chassis="
                ++ show (idx + 2)
                ++ ",slot="
                ++ show (idx + 2)
            ]
        )
        ( zip
            [0 :: Int ..]
            (filter ((== "virtio") . VS.vdsIfKind) (VS.vsDrives spec))
        )

    -- The controller is itself on a native PCIe root port. Its SCSI
    -- child bus is then stable for boot-time and live-attached drives.
    staticScsiPortArgs =
      [ "-device"
      , "pcie-root-port,id=scsi-rp,chassis=1,slot=1"
      ]

    -- Keep one SCSI controller in every VM so SCSI disks attached
    -- before boot and disks added later use the same hot-pluggable
    -- bus. The controller itself sits on a native PCIe root port.
    scsiControllerArgs =
      [ "-device"
      , "virtio-scsi-pci,id=scsi0,bus=scsi-rp"
      ]

    vsockArgs = case VS.vsVsockCid spec of
      Just cid ->
        [ "-device"
        , "vhost-vsock-pci,guest-cid=" ++ show cid ++ ",id=vsock0"
        ]
      Nothing -> []

    balloonArgs = if VS.vsBalloon spec then ["-device", "virtio-balloon-pci,id=balloon0"] else []

    rngArgs =
      if VS.vsRng spec
        then ["-object", "rng-random,id=rng0,filename=/dev/urandom", "-device", "virtio-rng-pci,rng=rng0,id=virtio-rng0"]
        else []

    guestAgentArgs =
      [ "-device"
      , "virtio-serial,id=virtio-serial0"
      , "-chardev"
      , "socket,id=qga0,path=" ++ guestAgentSock ++ ",server=on,wait=off"
      , "-device"
      , "virtserialport,chardev=qga0,name=org.qemu.guest_agent.0"
      ]

    tpmArgs
      | VS.vsTpm spec =
          [ "-chardev"
          , "socket,id=chrtpm,path=" ++ (vmRuntimeDir </> "swtpm.sock")
          , "-tpmdev"
          , "emulator,id=tpm0,chardev=chrtpm"
          , "-device"
          , "tpm-crb,tpmdev=tpm0"
          ]
      | otherwise = []

    displayArgs
      | VS.vsHeadless spec = serialConsoleArgs
      | otherwise = spiceArgs ++ usbRedirArgs

    -- hda-micro provides both a speaker and a microphone to the guest.
    -- Each row gets its own backend and HDA controller, so multiple cards
    -- can use different host sinks and sources.
    audioArgsSpec audioDevice =
      let ident = show (VS.vasAudioDeviceId audioDevice)
          backendId = "audio" ++ ident
          controllerId = "hda" ++ ident
          options = T.unpack (VS.vasOptions audioDevice)
          deviceArgs = case VS.vasModel audioDevice of
            "virtio-sound" -> ["-device", "virtio-sound-pci,audiodev=" ++ backendId]
            "AC97" -> ["-device", "AC97,audiodev=" ++ backendId]
            controller -> ["-device", T.unpack controller ++ ",id=" ++ controllerId, "-device", "hda-micro,bus=" ++ controllerId ++ ".0,audiodev=" ++ backendId]
       in [ "-audiodev"
          , (if VS.vasBackend audioDevice == "pulse" then "pa" else T.unpack (VS.vasBackend audioDevice))
              ++ ",id="
              ++ backendId
              ++ (if null options then "" else "," ++ options)
          ]
            ++ deviceArgs

    spicePort = fromMaybe 0 (VS.vsSpicePort spec)

    serialConsoleArgs =
      [ "-chardev"
      , "socket,id=serial0,path=" ++ serialSock ++ ",server=on,wait=off"
      , "-serial"
      , "chardev:serial0"
      , "-display"
      , "none"
      , "-vga"
      , "none"
      ]

    spiceArgs =
      [ "-spice"
      , "addr="
          ++ T.unpack (VS.vsSpiceBindAddr spec)
          ++ ",port="
          ++ show spicePort
          ++ ",disable-ticketing=off"
      , "-chardev"
      , "spicevmc,id=vdagent,name=vdagent"
      , "-vga"
      , "none"
      , "-device"
      , case VS.vsGraphicsAdapter spec of
          GraphicsVirtioVga -> "virtio-vga"
          GraphicsQxlVga -> "qxl-vga"
          GraphicsVga -> "VGA"
          GraphicsVirtioGpuPci -> "virtio-gpu-pci"
          GraphicsVirtioVgaGl -> "virtio-vga-gl"
          GraphicsVirtioGpuGlPci -> "virtio-gpu-gl-pci"
      , "-device"
      , "virtserialport,chardev=vdagent,name=com.redhat.spice.0"
      , -- webdav folder sharing support
        "-chardev"
      , "spiceport,id=webdav,name=org.spice-space.webdav.0"
      , "-device"
      , "virtserialport,bus=virtio-serial0.0,chardev=webdav,id=spice-webdav,name=org.spice-space.webdav.0"
      ]
        ++ if VS.vsGraphicsAdapter spec `elem` [GraphicsVirtioVgaGl, GraphicsVirtioGpuGlPci]
          then ["-display", "egl-headless"]
          else []

    usbRedirArgs =
      [ "-device"
      , "nec-usb-xhci,id=xhci"
      , "-chardev"
      , "spicevmc,id=usbredirchardev1,name=usbredir"
      , "-device"
      , "usb-redir,chardev=usbredirchardev1,id=usbredirdev1"
      , "-chardev"
      , "spicevmc,id=usbredirchardev2,name=usbredir"
      , "-device"
      , "usb-redir,chardev=usbredirchardev2,id=usbredirdev2"
      , "-chardev"
      , "spicevmc,id=usbredirchardev3,name=usbredir"
      , "-device"
      , "usb-redir,chardev=usbredirchardev3,id=usbredirdev3"
      ]

    monitorArgs =
      [ "-monitor"
      , "unix:" ++ monitorSock ++ ",server,nowait"
      , "-qmp"
      , "unix:" ++ qmpSock ++ ",server,nowait"
      ]

    sharedDirArgsSpec :: (Int, VS.VmSharedDirSpec) -> [String]
    sharedDirArgsSpec (idx, d) =
      let charId = "virtiofs" ++ show idx
          tag = T.unpack (VS.vssTag d)
          socketPath = vmRuntimeDir </> "virtiofsd-" ++ tag ++ ".sock"
       in [ "-chardev"
          , "socket,id=" ++ charId ++ ",path=" ++ socketPath
          , "-device"
          , "vhost-user-fs-pci,chardev=" ++ charId ++ ",tag=" ++ tag
          ]

-- | Per-drive argv assembly for 'buildQemuCommandFromSpec'.
-- The wire-level 'VS.VmDriveSpec' already carries an absolute
-- 'vdsDiskFilePath' (or 'Nothing' for a drive with no media) —
-- the daemon resolved it from the DB.
--
-- CD-ROM drives are always emitted in legacy @-drive@ form carrying
-- an @id=@: the QMP media eject\/change commands address drives by
-- that legacy id, and an empty tray is expressed by omitting
-- @file=@\/@format=@.
driveArgsSpec :: VS.VmDriveSpec -> [String]
driveArgsSpec d =
  let ifKind = T.unpack (VS.vdsIfKind d)
   in case ifKind of
        "virtio" ->
          hotpluggableDriveArgs
            "virtio-blk-pci"
            ("virtio-rp-" ++ driveId)
            True
        "scsi" ->
          if isCdrom
            then
              cdromDriveArgs
                "none"
                ++ [ "-device"
                   , "scsi-cd,id=" ++ deviceId ++ ",drive=" ++ nodeName ++ ",bus=scsi0.0"
                   ]
            else hotpluggableDriveArgs "scsi-hd" "scsi0.0" False
        "pflash" ->
          [ "-drive"
          , intercalate "," $
              catMaybes
                [ fileArg
                , formatArg
                , Just "if=pflash"
                , readOnlyFlag
                ]
          ]
        "floppy" ->
          [ "-drive"
          , intercalate "," $
              catMaybes
                [ fileArg
                , formatArg
                , Just "if=floppy"
                , readOnlyFlag
                ]
          ]
        _ | isCdrom -> cdromDriveArgs (ifForQemu ifKind)
        _ ->
          [ "-drive"
          , intercalate "," $
              catMaybes
                [ fileArg
                , formatArg
                , Just $ "if=" ++ ifForQemu ifKind
                , case T.unpack (VS.vdsMedia d) of
                    "" -> Nothing
                    m -> Just $ "media=" ++ m
                , Just $ "cache=" ++ T.unpack (VS.vdsCache d)
                , if VS.vdsDiscard d
                    then Just "discard=on"
                    else Just "discard=off"
                , readOnlyFlag
                ]
          ]
  where
    driveId = show (VS.vdsDriveId d)
    nodeName = "drive-" ++ driveId
    deviceId = "device-" ++ driveId
    isCdrom = VS.vdsMedia d == "cdrom"
    readOnlyFlag =
      if VS.vdsReadOnly d then Just "readonly=on" else Nothing
    -- A drive with no media (ejected CD-ROM tray) gets neither
    -- @file=@ nor @format=@.
    (fileArg, formatArg) =
      case VS.vdsDiskFilePath d of
        Just path ->
          ( Just ("file=" ++ T.unpack path)
          , Just ("format=" ++ T.unpack (VS.vdsFormat d))
          )
        Nothing -> (Nothing, Nothing)
    fileNodeArg = fmap ("file.filename=" ++) (T.unpack <$> VS.vdsDiskFilePath d)

    -- Legacy @-drive@ line for CD-ROM drives. @if@ is @none@ for
    -- drives attached through a @-device@ (SCSI) and the bus name
    -- for IDE\/SATA\/NVMe.
    cdromDriveArgs ifMode =
      [ "-drive"
      , intercalate "," $
          catMaybes
            [ Just ("id=" ++ nodeName)
            , Just ("if=" ++ ifMode)
            , fileArg
            , formatArg
            , Just "media=cdrom"
            , readOnlyFlag
            ]
      ]

    hotpluggableDriveArgs driver bus supportsDiscard =
      [ "-blockdev"
      , intercalate
          ","
          ( [ "driver=" ++ T.unpack (VS.vdsFormat d)
            , "node-name=" ++ nodeName
            , "read-only=" ++ qemuBool (VS.vdsReadOnly d)
            , "cache.direct=" ++ qemuBool cacheDirect
            , "cache.no-flush=" ++ qemuBool cacheNoFlush
            , "discard=" ++ if VS.vdsDiscard d then "unmap" else "ignore"
            , "file.driver=file"
            ]
              ++ catMaybes [fileNodeArg]
              ++ [ "file.read-only=" ++ qemuBool (VS.vdsReadOnly d)
                 ]
          )
      , "-device"
      , intercalate "," $
          [ driver
          , "id=" ++ deviceId
          , "drive=" ++ nodeName
          , "bus=" ++ bus
          , "write-cache=" ++ qemuBool writeCache
          ]
            ++ ["discard=" ++ qemuBool (VS.vdsDiscard d) | supportsDiscard]
      ]

    (cacheDirect, cacheNoFlush, writeCache) = cacheSettings (VS.vdsCache d)

    cacheSettings "none" = (True, True, True)
    cacheSettings "writeback" = (False, False, True)
    cacheSettings "writethrough" = (False, False, False)
    cacheSettings "directsync" = (True, False, True)
    cacheSettings "unsafe" = (False, True, True)
    cacheSettings _ = (False, False, True)

    qemuBool True = "on"
    qemuBool False = "off"

    ifForQemu "nvme" = "none" -- NVMe uses -device instead
    ifForQemu other = other

-- | Per-NIC argv assembly for 'buildQemuCommandFromSpec'.
-- For managed and bridge NICs the daemon's @assembleVmSpec@
-- pre-resolves the TAP name via netd, so @vnsHostDevice@ is the
-- persistent TAP ifname by the time the agent sees the spec — no
-- agent ↔ netd cross-talk needed. Bridge NICs use the same TAP
-- shape as managed; the difference (which host bridge the TAP is
-- slaved to) is fully handled netd-side.
netArgsSpec :: (Int, VS.VmNetIfSpec) -> [String]
netArgsSpec (idx, n) =
  let netId = "net" ++ show idx
      hostDev = T.unpack (VS.vnsHostDevice n)
      mac = T.unpack (VS.vnsMacAddress n)
      netdev = case T.unpack (VS.vnsIfType n) of
        "user" ->
          let userOpts = if null hostDev then "" else "," ++ hostDev
           in ["-netdev", "user,id=" ++ netId ++ userOpts]
        "tap" ->
          ["-netdev", "tap,id=" ++ netId ++ ",ifname=" ++ hostDev ++ ",script=no,downscript=no"]
        "bridge" ->
          ["-netdev", "tap,id=" ++ netId ++ ",ifname=" ++ hostDev ++ ",script=no,downscript=no"]
        "macvtap" ->
          ["-netdev", "tap,id=" ++ netId ++ ",fd=3"]
        "vde" ->
          ["-netdev", "vde,id=" ++ netId ++ ",sock=" ++ hostDev]
        "managed" ->
          ["-netdev", "tap,id=" ++ netId ++ ",ifname=" ++ hostDev ++ ",script=no,downscript=no"]
        _ -> []
   in netdev ++ ["-device", T.unpack (VS.vnsModel n) ++ ",netdev=" ++ netId ++ ",mac=" ++ mac]
