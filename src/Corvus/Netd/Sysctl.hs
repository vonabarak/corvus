{-# LANGUAGE OverloadedStrings #-}

-- | Typed sysctl shims for the network agent.
--
-- The Cap'n Proto schema deliberately does NOT expose a generic
-- @setSysctl(key, value)@ method — that would let a compromised
-- daemon flip arbitrary kernel knobs (e.g.
-- `kernel.unprivileged_userns_clone`, `kernel.modules_disabled`)
-- to weaken the host. Every kernel param the daemon legitimately
-- needs gets its own typed wrapper here.
module Corvus.Netd.Sysctl
  ( NetFamily (..)
  , ensureIpForwarding
  , setIpForwarding
  )
where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO

-- | IP family selector. Mirrors the schema's @NetFamily@ enum so
-- the cap impl can pass it through without an extra conversion.
data NetFamily = V4 | V6
  deriving stock (Eq, Show)

-- | Toggle IPv4 or IPv6 forwarding. Writes directly to
-- @/proc/sys/net/(ipv4|ipv6/conf/all)/(ip_)?forward@ — equivalent
-- to @sysctl -w net.ipv4.ip_forward=1@ but avoids a fork+exec.
--
-- Throws 'IOError' on failure (e.g. /proc not writable, agent
-- not running as root). The cap impl catches and converts to
-- the Cap'n Proto error envelope.
setIpForwarding :: Bool -> NetFamily -> IO ()
setIpForwarding enabled family = do
  let path = procPath family
      value = if enabled then "1" else "0"
  writeFile path value

-- | Enable forwarding if it is currently disabled.
ensureIpForwarding :: NetFamily -> IO ()
ensureIpForwarding family = do
  value <- T.strip <$> TIO.readFile (procPath family)
  case value of
    "0" -> setIpForwarding True family
    "1" -> pure ()
    _ -> ioError (userError ("unexpected forwarding value: " <> show value))

procPath :: NetFamily -> FilePath
procPath V4 = "/proc/sys/net/ipv4/ip_forward"
procPath V6 = "/proc/sys/net/ipv6/conf/all/forwarding"
