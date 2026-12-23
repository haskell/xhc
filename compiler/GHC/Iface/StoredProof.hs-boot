module GHC.Iface.StoredProof where

import GHC.Prelude

import GHC.Driver.Env.Types (HscEnv)
import GHC.Unit.Module (Module)
import GHC.Unit.Module.ModIface (ModIface)

staleStoredProof :: HscEnv -> ModIface -> IO (Maybe (Module, Module))
