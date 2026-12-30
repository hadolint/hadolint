module Hadolint.Utils
  ( hasCacheOrTmpfsMount,
    hasCacheOrTmpfsMountWith,
    hasCacheOrTmpfsMountMatching
  )
where

import qualified Data.Set as Set
import qualified Data.Text as Text
import Language.Docker.Syntax


-- Returns true if the given RunFlags contain a mount of type cache or tmpfs at
-- a location that contains the path fragment `frag`.
hasCacheOrTmpfsMountWith :: Text.Text -> RunFlags -> Bool
hasCacheOrTmpfsMountWith frag = hasCacheOrTmpfsMountMatching (Text.isInfixOf frag)

hasCacheOrTmpfsMountMatching :: (Text.Text -> Bool) -> RunFlags -> Bool
hasCacheOrTmpfsMountMatching matches RunFlags { mount } = any check mount
  where
    check (CacheMount CacheOpts {cTarget = TargetPath t}) = matches t
    check (TmpfsMount TmpOpts {tTarget = TargetPath t}) = matches t
    check _ = False

-- Returns true if the given RunFlags contain a mount of type cache or tmpfs
hasCacheOrTmpfsMount :: RunFlags -> Bool
hasCacheOrTmpfsMount RunFlags { mount } =
  not ( null $ Set.filter isCacheOrTmpfsMount mount)

isCacheOrTmpfsMount :: RunMount -> Bool
isCacheOrTmpfsMount (CacheMount _) = True
isCacheOrTmpfsMount (TmpfsMount _) = True
isCacheOrTmpfsMount _ = False
