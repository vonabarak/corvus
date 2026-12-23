{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE EmptyDataDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-unused-type-patterns #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unticked-promoted-constructors #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}
{-# OPTIONS_GHC -Wno-missing-deriving-strategies #-}
module Capnp.Gen.Enums where
import qualified Capnp.Repr as R
import qualified Capnp.Repr.Parsed as RP
import qualified Capnp.Basics as Basics
import qualified GHC.OverloadedLabels as OL
import qualified Capnp.GenHelpers as GH
import qualified Capnp.Classes as C
import qualified GHC.Generics as Generics
import qualified Prelude as Std_
import qualified Data.Word as Std_
import qualified Data.Int as Std_
import Prelude ((<$>), (<*>), (>>=))
data VmStatus 
    = VmStatus'stopped 
    | VmStatus'starting 
    | VmStatus'running 
    | VmStatus'stopping 
    | VmStatus'paused 
    | VmStatus'error 
    | VmStatus'saved 
    | VmStatus'saving 
    | VmStatus'loading 
    | VmStatus'migrating 
    | VmStatus'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor VmStatus) = (R.Data R.Sz16)
instance (C.HasTypeId VmStatus) where
    typeId  = 16042181794392547501
instance (Std_.Enum VmStatus) where
    toEnum n_ = case n_ of
        0 ->
            VmStatus'stopped
        1 ->
            VmStatus'starting
        2 ->
            VmStatus'running
        3 ->
            VmStatus'stopping
        4 ->
            VmStatus'paused
        5 ->
            VmStatus'error
        6 ->
            VmStatus'saved
        7 ->
            VmStatus'saving
        8 ->
            VmStatus'loading
        9 ->
            VmStatus'migrating
        tag_ ->
            (VmStatus'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (VmStatus'stopped) ->
            0
        (VmStatus'starting) ->
            1
        (VmStatus'running) ->
            2
        (VmStatus'stopping) ->
            3
        (VmStatus'paused) ->
            4
        (VmStatus'error) ->
            5
        (VmStatus'saved) ->
            6
        (VmStatus'saving) ->
            7
        (VmStatus'loading) ->
            8
        (VmStatus'migrating) ->
            9
        (VmStatus'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord VmStatus) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse VmStatus VmStatus) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList VmStatus) where
    type ListAllocHint VmStatus = Std_.Int
instance (C.EstimateListAlloc VmStatus VmStatus)
data DriveInterface 
    = DriveInterface'virtio 
    | DriveInterface'ide 
    | DriveInterface'scsi 
    | DriveInterface'sata 
    | DriveInterface'nvme 
    | DriveInterface'pflash 
    | DriveInterface'floppy 
    | DriveInterface'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor DriveInterface) = (R.Data R.Sz16)
instance (C.HasTypeId DriveInterface) where
    typeId  = 12975139502622129028
instance (Std_.Enum DriveInterface) where
    toEnum n_ = case n_ of
        0 ->
            DriveInterface'virtio
        1 ->
            DriveInterface'ide
        2 ->
            DriveInterface'scsi
        3 ->
            DriveInterface'sata
        4 ->
            DriveInterface'nvme
        5 ->
            DriveInterface'pflash
        6 ->
            DriveInterface'floppy
        tag_ ->
            (DriveInterface'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (DriveInterface'virtio) ->
            0
        (DriveInterface'ide) ->
            1
        (DriveInterface'scsi) ->
            2
        (DriveInterface'sata) ->
            3
        (DriveInterface'nvme) ->
            4
        (DriveInterface'pflash) ->
            5
        (DriveInterface'floppy) ->
            6
        (DriveInterface'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord DriveInterface) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse DriveInterface DriveInterface) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList DriveInterface) where
    type ListAllocHint DriveInterface = Std_.Int
instance (C.EstimateListAlloc DriveInterface DriveInterface)
data DriveFormat 
    = DriveFormat'qcow2 
    | DriveFormat'raw 
    | DriveFormat'vmdk 
    | DriveFormat'vdi 
    | DriveFormat'vpc 
    | DriveFormat'vhdx 
    | DriveFormat'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor DriveFormat) = (R.Data R.Sz16)
instance (C.HasTypeId DriveFormat) where
    typeId  = 18085981199538007448
instance (Std_.Enum DriveFormat) where
    toEnum n_ = case n_ of
        0 ->
            DriveFormat'qcow2
        1 ->
            DriveFormat'raw
        2 ->
            DriveFormat'vmdk
        3 ->
            DriveFormat'vdi
        4 ->
            DriveFormat'vpc
        5 ->
            DriveFormat'vhdx
        tag_ ->
            (DriveFormat'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (DriveFormat'qcow2) ->
            0
        (DriveFormat'raw) ->
            1
        (DriveFormat'vmdk) ->
            2
        (DriveFormat'vdi) ->
            3
        (DriveFormat'vpc) ->
            4
        (DriveFormat'vhdx) ->
            5
        (DriveFormat'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord DriveFormat) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse DriveFormat DriveFormat) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList DriveFormat) where
    type ListAllocHint DriveFormat = Std_.Int
instance (C.EstimateListAlloc DriveFormat DriveFormat)
data DriveMedia 
    = DriveMedia'disk 
    | DriveMedia'cdrom 
    | DriveMedia'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor DriveMedia) = (R.Data R.Sz16)
instance (C.HasTypeId DriveMedia) where
    typeId  = 9874747946360888652
instance (Std_.Enum DriveMedia) where
    toEnum n_ = case n_ of
        0 ->
            DriveMedia'disk
        1 ->
            DriveMedia'cdrom
        tag_ ->
            (DriveMedia'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (DriveMedia'disk) ->
            0
        (DriveMedia'cdrom) ->
            1
        (DriveMedia'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord DriveMedia) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse DriveMedia DriveMedia) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList DriveMedia) where
    type ListAllocHint DriveMedia = Std_.Int
instance (C.EstimateListAlloc DriveMedia DriveMedia)
data CacheType 
    = CacheType'none 
    | CacheType'writeback 
    | CacheType'writethrough 
    | CacheType'directsync 
    | CacheType'unsafe 
    | CacheType'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor CacheType) = (R.Data R.Sz16)
instance (C.HasTypeId CacheType) where
    typeId  = 16966865199020515970
instance (Std_.Enum CacheType) where
    toEnum n_ = case n_ of
        0 ->
            CacheType'none
        1 ->
            CacheType'writeback
        2 ->
            CacheType'writethrough
        3 ->
            CacheType'directsync
        4 ->
            CacheType'unsafe
        tag_ ->
            (CacheType'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (CacheType'none) ->
            0
        (CacheType'writeback) ->
            1
        (CacheType'writethrough) ->
            2
        (CacheType'directsync) ->
            3
        (CacheType'unsafe) ->
            4
        (CacheType'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord CacheType) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse CacheType CacheType) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList CacheType) where
    type ListAllocHint CacheType = Std_.Int
instance (C.EstimateListAlloc CacheType CacheType)
data NetInterfaceType 
    = NetInterfaceType'user 
    | NetInterfaceType'tap 
    | NetInterfaceType'bridge 
    | NetInterfaceType'macvtap 
    | NetInterfaceType'vde 
    | NetInterfaceType'managed 
    | NetInterfaceType'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor NetInterfaceType) = (R.Data R.Sz16)
instance (C.HasTypeId NetInterfaceType) where
    typeId  = 12438602364159069701
instance (Std_.Enum NetInterfaceType) where
    toEnum n_ = case n_ of
        0 ->
            NetInterfaceType'user
        1 ->
            NetInterfaceType'tap
        2 ->
            NetInterfaceType'bridge
        3 ->
            NetInterfaceType'macvtap
        4 ->
            NetInterfaceType'vde
        5 ->
            NetInterfaceType'managed
        tag_ ->
            (NetInterfaceType'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (NetInterfaceType'user) ->
            0
        (NetInterfaceType'tap) ->
            1
        (NetInterfaceType'bridge) ->
            2
        (NetInterfaceType'macvtap) ->
            3
        (NetInterfaceType'vde) ->
            4
        (NetInterfaceType'managed) ->
            5
        (NetInterfaceType'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord NetInterfaceType) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse NetInterfaceType NetInterfaceType) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList NetInterfaceType) where
    type ListAllocHint NetInterfaceType = Std_.Int
instance (C.EstimateListAlloc NetInterfaceType NetInterfaceType)
data SharedDirCache 
    = SharedDirCache'always 
    | SharedDirCache'auto 
    | SharedDirCache'never 
    | SharedDirCache'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor SharedDirCache) = (R.Data R.Sz16)
instance (C.HasTypeId SharedDirCache) where
    typeId  = 11716759257366294022
instance (Std_.Enum SharedDirCache) where
    toEnum n_ = case n_ of
        0 ->
            SharedDirCache'always
        1 ->
            SharedDirCache'auto
        2 ->
            SharedDirCache'never
        tag_ ->
            (SharedDirCache'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (SharedDirCache'always) ->
            0
        (SharedDirCache'auto) ->
            1
        (SharedDirCache'never) ->
            2
        (SharedDirCache'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord SharedDirCache) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse SharedDirCache SharedDirCache) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList SharedDirCache) where
    type ListAllocHint SharedDirCache = Std_.Int
instance (C.EstimateListAlloc SharedDirCache SharedDirCache)
data AudioBackend 
    = AudioBackend'pulse 
    | AudioBackend'pipewire 
    | AudioBackend'spice 
    | AudioBackend'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor AudioBackend) = (R.Data R.Sz16)
instance (C.HasTypeId AudioBackend) where
    typeId  = 12589244741375744398
instance (Std_.Enum AudioBackend) where
    toEnum n_ = case n_ of
        0 ->
            AudioBackend'pulse
        1 ->
            AudioBackend'pipewire
        2 ->
            AudioBackend'spice
        tag_ ->
            (AudioBackend'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (AudioBackend'pulse) ->
            0
        (AudioBackend'pipewire) ->
            1
        (AudioBackend'spice) ->
            2
        (AudioBackend'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord AudioBackend) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse AudioBackend AudioBackend) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList AudioBackend) where
    type ListAllocHint AudioBackend = Std_.Int
instance (C.EstimateListAlloc AudioBackend AudioBackend)
data AudioDeviceModel 
    = AudioDeviceModel'virtioSound 
    | AudioDeviceModel'intelHda 
    | AudioDeviceModel'ich9IntelHda 
    | AudioDeviceModel'ac97 
    | AudioDeviceModel'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor AudioDeviceModel) = (R.Data R.Sz16)
instance (C.HasTypeId AudioDeviceModel) where
    typeId  = 13698306348489007884
instance (Std_.Enum AudioDeviceModel) where
    toEnum n_ = case n_ of
        0 ->
            AudioDeviceModel'virtioSound
        1 ->
            AudioDeviceModel'intelHda
        2 ->
            AudioDeviceModel'ich9IntelHda
        3 ->
            AudioDeviceModel'ac97
        tag_ ->
            (AudioDeviceModel'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (AudioDeviceModel'virtioSound) ->
            0
        (AudioDeviceModel'intelHda) ->
            1
        (AudioDeviceModel'ich9IntelHda) ->
            2
        (AudioDeviceModel'ac97) ->
            3
        (AudioDeviceModel'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord AudioDeviceModel) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse AudioDeviceModel AudioDeviceModel) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList AudioDeviceModel) where
    type ListAllocHint AudioDeviceModel = Std_.Int
instance (C.EstimateListAlloc AudioDeviceModel AudioDeviceModel)
data NetworkDeviceModel 
    = NetworkDeviceModel'virtioNetPci 
    | NetworkDeviceModel'virtioNetPciNonTransitional 
    | NetworkDeviceModel'virtioNetPciTransitional 
    | NetworkDeviceModel'e1000 
    | NetworkDeviceModel'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor NetworkDeviceModel) = (R.Data R.Sz16)
instance (C.HasTypeId NetworkDeviceModel) where
    typeId  = 11688245959880617245
instance (Std_.Enum NetworkDeviceModel) where
    toEnum n_ = case n_ of
        0 ->
            NetworkDeviceModel'virtioNetPci
        1 ->
            NetworkDeviceModel'virtioNetPciNonTransitional
        2 ->
            NetworkDeviceModel'virtioNetPciTransitional
        3 ->
            NetworkDeviceModel'e1000
        tag_ ->
            (NetworkDeviceModel'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (NetworkDeviceModel'virtioNetPci) ->
            0
        (NetworkDeviceModel'virtioNetPciNonTransitional) ->
            1
        (NetworkDeviceModel'virtioNetPciTransitional) ->
            2
        (NetworkDeviceModel'e1000) ->
            3
        (NetworkDeviceModel'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord NetworkDeviceModel) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse NetworkDeviceModel NetworkDeviceModel) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList NetworkDeviceModel) where
    type ListAllocHint NetworkDeviceModel = Std_.Int
instance (C.EstimateListAlloc NetworkDeviceModel NetworkDeviceModel)
data GraphicsAdapter 
    = GraphicsAdapter'virtioVga 
    | GraphicsAdapter'qxlVga 
    | GraphicsAdapter'vga 
    | GraphicsAdapter'virtioGpuPci 
    | GraphicsAdapter'virtioVgaGl 
    | GraphicsAdapter'virtioGpuGlPci 
    | GraphicsAdapter'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor GraphicsAdapter) = (R.Data R.Sz16)
instance (C.HasTypeId GraphicsAdapter) where
    typeId  = 15851014926010048338
instance (Std_.Enum GraphicsAdapter) where
    toEnum n_ = case n_ of
        0 ->
            GraphicsAdapter'virtioVga
        1 ->
            GraphicsAdapter'qxlVga
        2 ->
            GraphicsAdapter'vga
        3 ->
            GraphicsAdapter'virtioGpuPci
        4 ->
            GraphicsAdapter'virtioVgaGl
        5 ->
            GraphicsAdapter'virtioGpuGlPci
        tag_ ->
            (GraphicsAdapter'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (GraphicsAdapter'virtioVga) ->
            0
        (GraphicsAdapter'qxlVga) ->
            1
        (GraphicsAdapter'vga) ->
            2
        (GraphicsAdapter'virtioGpuPci) ->
            3
        (GraphicsAdapter'virtioVgaGl) ->
            4
        (GraphicsAdapter'virtioGpuGlPci) ->
            5
        (GraphicsAdapter'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord GraphicsAdapter) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse GraphicsAdapter GraphicsAdapter) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList GraphicsAdapter) where
    type ListAllocHint GraphicsAdapter = Std_.Int
instance (C.EstimateListAlloc GraphicsAdapter GraphicsAdapter)
data TemplateCloneStrategy 
    = TemplateCloneStrategy'clone 
    | TemplateCloneStrategy'overlay 
    | TemplateCloneStrategy'direct 
    | TemplateCloneStrategy'create 
    | TemplateCloneStrategy'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor TemplateCloneStrategy) = (R.Data R.Sz16)
instance (C.HasTypeId TemplateCloneStrategy) where
    typeId  = 12806442252199992262
instance (Std_.Enum TemplateCloneStrategy) where
    toEnum n_ = case n_ of
        0 ->
            TemplateCloneStrategy'clone
        1 ->
            TemplateCloneStrategy'overlay
        2 ->
            TemplateCloneStrategy'direct
        3 ->
            TemplateCloneStrategy'create
        tag_ ->
            (TemplateCloneStrategy'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (TemplateCloneStrategy'clone) ->
            0
        (TemplateCloneStrategy'overlay) ->
            1
        (TemplateCloneStrategy'direct) ->
            2
        (TemplateCloneStrategy'create) ->
            3
        (TemplateCloneStrategy'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord TemplateCloneStrategy) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse TemplateCloneStrategy TemplateCloneStrategy) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList TemplateCloneStrategy) where
    type ListAllocHint TemplateCloneStrategy = Std_.Int
instance (C.EstimateListAlloc TemplateCloneStrategy TemplateCloneStrategy)
data TaskSubsystem 
    = TaskSubsystem'vm 
    | TaskSubsystem'disk 
    | TaskSubsystem'network 
    | TaskSubsystem'sshKey 
    | TaskSubsystem'template 
    | TaskSubsystem'sharedDir 
    | TaskSubsystem'snapshot 
    | TaskSubsystem'system 
    | TaskSubsystem'apply 
    | TaskSubsystem'build 
    | TaskSubsystem'node 
    | TaskSubsystem'migration 
    | TaskSubsystem'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor TaskSubsystem) = (R.Data R.Sz16)
instance (C.HasTypeId TaskSubsystem) where
    typeId  = 11109553244217234025
instance (Std_.Enum TaskSubsystem) where
    toEnum n_ = case n_ of
        0 ->
            TaskSubsystem'vm
        1 ->
            TaskSubsystem'disk
        2 ->
            TaskSubsystem'network
        3 ->
            TaskSubsystem'sshKey
        4 ->
            TaskSubsystem'template
        5 ->
            TaskSubsystem'sharedDir
        6 ->
            TaskSubsystem'snapshot
        7 ->
            TaskSubsystem'system
        8 ->
            TaskSubsystem'apply
        9 ->
            TaskSubsystem'build
        10 ->
            TaskSubsystem'node
        11 ->
            TaskSubsystem'migration
        tag_ ->
            (TaskSubsystem'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (TaskSubsystem'vm) ->
            0
        (TaskSubsystem'disk) ->
            1
        (TaskSubsystem'network) ->
            2
        (TaskSubsystem'sshKey) ->
            3
        (TaskSubsystem'template) ->
            4
        (TaskSubsystem'sharedDir) ->
            5
        (TaskSubsystem'snapshot) ->
            6
        (TaskSubsystem'system) ->
            7
        (TaskSubsystem'apply) ->
            8
        (TaskSubsystem'build) ->
            9
        (TaskSubsystem'node) ->
            10
        (TaskSubsystem'migration) ->
            11
        (TaskSubsystem'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord TaskSubsystem) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse TaskSubsystem TaskSubsystem) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList TaskSubsystem) where
    type ListAllocHint TaskSubsystem = Std_.Int
instance (C.EstimateListAlloc TaskSubsystem TaskSubsystem)
data TaskResult 
    = TaskResult'running 
    | TaskResult'success 
    | TaskResult'error 
    | TaskResult'notStarted 
    | TaskResult'cancelled 
    | TaskResult'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor TaskResult) = (R.Data R.Sz16)
instance (C.HasTypeId TaskResult) where
    typeId  = 15131102630855907230
instance (Std_.Enum TaskResult) where
    toEnum n_ = case n_ of
        0 ->
            TaskResult'running
        1 ->
            TaskResult'success
        2 ->
            TaskResult'error
        3 ->
            TaskResult'notStarted
        4 ->
            TaskResult'cancelled
        tag_ ->
            (TaskResult'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (TaskResult'running) ->
            0
        (TaskResult'success) ->
            1
        (TaskResult'error) ->
            2
        (TaskResult'notStarted) ->
            3
        (TaskResult'cancelled) ->
            4
        (TaskResult'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord TaskResult) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse TaskResult TaskResult) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList TaskResult) where
    type ListAllocHint TaskResult = Std_.Int
instance (C.EstimateListAlloc TaskResult TaskResult)
data NodeAdminState 
    = NodeAdminState'online 
    | NodeAdminState'maintenance 
    | NodeAdminState'offline
    | NodeAdminState'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor NodeAdminState) = (R.Data R.Sz16)
instance (C.HasTypeId NodeAdminState) where
    typeId  = 10729504723721137657
instance (Std_.Enum NodeAdminState) where
    toEnum n_ = case n_ of
        0 ->
            NodeAdminState'online
        1 ->
            NodeAdminState'maintenance
        2 ->
            NodeAdminState'offline
        tag_ ->
            (NodeAdminState'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (NodeAdminState'online) ->
            0
        (NodeAdminState'maintenance) ->
            1
        (NodeAdminState'offline) ->
            2
        (NodeAdminState'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord NodeAdminState) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse NodeAdminState NodeAdminState) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList NodeAdminState) where
    type ListAllocHint NodeAdminState = Std_.Int
instance (C.EstimateListAlloc NodeAdminState NodeAdminState)
data QuiesceMode 
    = QuiesceMode'auto 
    | QuiesceMode'require 
    | QuiesceMode'skip 
    | QuiesceMode'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor QuiesceMode) = (R.Data R.Sz16)
instance (C.HasTypeId QuiesceMode) where
    typeId  = 17218588174649126735
instance (Std_.Enum QuiesceMode) where
    toEnum n_ = case n_ of
        0 ->
            QuiesceMode'auto
        1 ->
            QuiesceMode'require
        2 ->
            QuiesceMode'skip
        tag_ ->
            (QuiesceMode'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (QuiesceMode'auto) ->
            0
        (QuiesceMode'require) ->
            1
        (QuiesceMode'skip) ->
            2
        (QuiesceMode'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord QuiesceMode) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse QuiesceMode QuiesceMode) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList QuiesceMode) where
    type ListAllocHint QuiesceMode = Std_.Int
instance (C.EstimateListAlloc QuiesceMode QuiesceMode)
data ErrorCode 
    = ErrorCode'vmNotFound 
    | ErrorCode'diskNotFound 
    | ErrorCode'snapshotNotFound 
    | ErrorCode'driveNotFound 
    | ErrorCode'networkNotFound 
    | ErrorCode'netifNotFound 
    | ErrorCode'sshKeyNotFound 
    | ErrorCode'sharedDirNotFound 
    | ErrorCode'templateNotFound 
    | ErrorCode'taskNotFound 
    | ErrorCode'nodeNotFound 
    | ErrorCode'diskInUse 
    | ErrorCode'diskHasOverlays 
    | ErrorCode'vmMustBeStopped 
    | ErrorCode'vmNotRunning 
    | ErrorCode'vmHeadless 
    | ErrorCode'networkInUse 
    | ErrorCode'networkAlreadyRunning 
    | ErrorCode'networkNotRunning 
    | ErrorCode'sshKeyInUse 
    | ErrorCode'nodeInUse 
    | ErrorCode'invalidTransition 
    | ErrorCode'formatNotSupported 
    | ErrorCode'guestAgentNotEnabled 
    | ErrorCode'guestAgentError 
    | ErrorCode'ambiguousRef 
    | ErrorCode'internalError 
    | ErrorCode'protocolError 
    | ErrorCode'audioDeviceNotFound 
    | ErrorCode'balloonDeviceNotEnabled 
    | ErrorCode'balloonDriverNotReady 
    | ErrorCode'invalidBalloonTarget 
    | ErrorCode'balloonError 
    | ErrorCode'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor ErrorCode) = (R.Data R.Sz16)
instance (C.HasTypeId ErrorCode) where
    typeId  = 11049940907491968090
instance (Std_.Enum ErrorCode) where
    toEnum n_ = case n_ of
        0 ->
            ErrorCode'vmNotFound
        1 ->
            ErrorCode'diskNotFound
        2 ->
            ErrorCode'snapshotNotFound
        3 ->
            ErrorCode'driveNotFound
        4 ->
            ErrorCode'networkNotFound
        5 ->
            ErrorCode'netifNotFound
        6 ->
            ErrorCode'sshKeyNotFound
        7 ->
            ErrorCode'sharedDirNotFound
        8 ->
            ErrorCode'templateNotFound
        9 ->
            ErrorCode'taskNotFound
        10 ->
            ErrorCode'nodeNotFound
        11 ->
            ErrorCode'diskInUse
        12 ->
            ErrorCode'diskHasOverlays
        13 ->
            ErrorCode'vmMustBeStopped
        14 ->
            ErrorCode'vmNotRunning
        15 ->
            ErrorCode'vmHeadless
        16 ->
            ErrorCode'networkInUse
        17 ->
            ErrorCode'networkAlreadyRunning
        18 ->
            ErrorCode'networkNotRunning
        19 ->
            ErrorCode'sshKeyInUse
        20 ->
            ErrorCode'nodeInUse
        21 ->
            ErrorCode'invalidTransition
        22 ->
            ErrorCode'formatNotSupported
        23 ->
            ErrorCode'guestAgentNotEnabled
        24 ->
            ErrorCode'guestAgentError
        25 ->
            ErrorCode'ambiguousRef
        26 ->
            ErrorCode'internalError
        27 ->
            ErrorCode'protocolError
        28 ->
            ErrorCode'audioDeviceNotFound
        29 ->
            ErrorCode'balloonDeviceNotEnabled
        30 ->
            ErrorCode'balloonDriverNotReady
        31 ->
            ErrorCode'invalidBalloonTarget
        32 ->
            ErrorCode'balloonError
        tag_ ->
            (ErrorCode'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (ErrorCode'vmNotFound) ->
            0
        (ErrorCode'diskNotFound) ->
            1
        (ErrorCode'snapshotNotFound) ->
            2
        (ErrorCode'driveNotFound) ->
            3
        (ErrorCode'networkNotFound) ->
            4
        (ErrorCode'netifNotFound) ->
            5
        (ErrorCode'sshKeyNotFound) ->
            6
        (ErrorCode'sharedDirNotFound) ->
            7
        (ErrorCode'templateNotFound) ->
            8
        (ErrorCode'taskNotFound) ->
            9
        (ErrorCode'nodeNotFound) ->
            10
        (ErrorCode'diskInUse) ->
            11
        (ErrorCode'diskHasOverlays) ->
            12
        (ErrorCode'vmMustBeStopped) ->
            13
        (ErrorCode'vmNotRunning) ->
            14
        (ErrorCode'vmHeadless) ->
            15
        (ErrorCode'networkInUse) ->
            16
        (ErrorCode'networkAlreadyRunning) ->
            17
        (ErrorCode'networkNotRunning) ->
            18
        (ErrorCode'sshKeyInUse) ->
            19
        (ErrorCode'nodeInUse) ->
            20
        (ErrorCode'invalidTransition) ->
            21
        (ErrorCode'formatNotSupported) ->
            22
        (ErrorCode'guestAgentNotEnabled) ->
            23
        (ErrorCode'guestAgentError) ->
            24
        (ErrorCode'ambiguousRef) ->
            25
        (ErrorCode'internalError) ->
            26
        (ErrorCode'protocolError) ->
            27
        (ErrorCode'audioDeviceNotFound) ->
            28
        (ErrorCode'balloonDeviceNotEnabled) ->
            29
        (ErrorCode'balloonDriverNotReady) ->
            30
        (ErrorCode'invalidBalloonTarget) ->
            31
        (ErrorCode'balloonError) ->
            32
        (ErrorCode'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord ErrorCode) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse ErrorCode ErrorCode) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList ErrorCode) where
    type ListAllocHint ErrorCode = Std_.Int
instance (C.EstimateListAlloc ErrorCode ErrorCode)
data UploadIfExists 
    = UploadIfExists'overwrite 
    | UploadIfExists'error 
    | UploadIfExists'skip 
    | UploadIfExists'update 
    | UploadIfExists'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor UploadIfExists) = (R.Data R.Sz16)
instance (C.HasTypeId UploadIfExists) where
    typeId  = 11357314644214791650
instance (Std_.Enum UploadIfExists) where
    toEnum n_ = case n_ of
        0 ->
            UploadIfExists'overwrite
        1 ->
            UploadIfExists'error
        2 ->
            UploadIfExists'skip
        3 ->
            UploadIfExists'update
        tag_ ->
            (UploadIfExists'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (UploadIfExists'overwrite) ->
            0
        (UploadIfExists'error) ->
            1
        (UploadIfExists'skip) ->
            2
        (UploadIfExists'update) ->
            3
        (UploadIfExists'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord UploadIfExists) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse UploadIfExists UploadIfExists) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList UploadIfExists) where
    type ListAllocHint UploadIfExists = Std_.Int
instance (C.EstimateListAlloc UploadIfExists UploadIfExists)
data GuestAgentState
    = GuestAgentState'unknown
    | GuestAgentState'reachable
    | GuestAgentState'busy
    | GuestAgentState'unreachable
    | GuestAgentState'disabled
    | GuestAgentState'inactive
    | GuestAgentState'unknown' Std_.Word16
    deriving(Std_.Eq
            ,Std_.Show
            ,Generics.Generic)
type instance (R.ReprFor GuestAgentState) = (R.Data R.Sz16)
instance (C.HasTypeId GuestAgentState) where
    typeId  = 12959727496019776223
instance (Std_.Enum GuestAgentState) where
    toEnum n_ = case n_ of
        0 ->
            GuestAgentState'unknown
        1 ->
            GuestAgentState'reachable
        2 ->
            GuestAgentState'busy
        3 ->
            GuestAgentState'unreachable
        4 ->
            GuestAgentState'disabled
        5 ->
            GuestAgentState'inactive
        tag_ ->
            (GuestAgentState'unknown' (Std_.fromIntegral tag_))
    fromEnum value_ = case value_ of
        (GuestAgentState'unknown) ->
            0
        (GuestAgentState'reachable) ->
            1
        (GuestAgentState'busy) ->
            2
        (GuestAgentState'unreachable) ->
            3
        (GuestAgentState'disabled) ->
            4
        (GuestAgentState'inactive) ->
            5
        (GuestAgentState'unknown' tag_) ->
            (Std_.fromIntegral tag_)
instance (C.IsWord GuestAgentState) where
    fromWord w_ = (Std_.toEnum (Std_.fromIntegral w_))
    toWord v_ = (Std_.fromIntegral (Std_.fromEnum v_))
instance (C.Parse GuestAgentState GuestAgentState) where
    parse  = GH.parseEnum
    encode  = GH.encodeEnum
instance (C.AllocateList GuestAgentState) where
    type ListAllocHint GuestAgentState = Std_.Int
instance (C.EstimateListAlloc GuestAgentState GuestAgentState)