{-# OPTIONS_GHC -Wno-orphans #-}
-- | The optional interface field with the results of checked definitions.
module GHC.Tc.Reuse.File
  ( ModuleKey(..), compilerIdentity, interfaceIdentity
  , writeDefinitions, readDefinitions, definitionHash
  ) where

import GHC.Prelude

import GHC.Hs.Expr (SourceFacts(..))
import GHC.Iface.Binary (CompressionIFace(NormalCompression), TraceBinIFace(QuietBinIFace), getWithUserData, putWithUserData)
import GHC.Iface.Recomp.Binary (computeFingerprint, putNameLiterally)
import GHC.Settings.Config (cProjectGitCommitId, cProjectVersion)
import GHC.Settings.Constants (hiVersion)
import GHC.Tc.Reuse.State (StoredDefinition(..), StoredUses(..))
import GHC.Types.Name.Cache (NameCache)
import GHC.Unit.Module (Module)
import GHC.Unit.Module.ModIface (IfaceSelfRecomp, ModIface_, mi_self_recomp_info)
import GHC.Utils.Binary
import GHC.Utils.Exception (evaluate)
import GHC.Utils.Fingerprint (Fingerprint, fingerprintByteString, fingerprintString)
import GHC.Utils.Panic (tryMost)

import Control.Monad (void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BSI
import System.Directory (getFileSize, getModificationTime)
import System.Environment (getExecutablePath)

{- Note [Stored definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
With -freuse-definitions, GHC writes an optional field in the primary
interface. The field holds a 'ModuleKey', the imported modules to load,
the 'StoredDefinition's and a checksum of the preceding bytes.

* The writer adds the field after fingerprinting. GHC replaces the
  interface and the cache together. A missing or damaged field is a miss.
  See Note [Reading stored definitions] in GHC.Iface.Binary.
* 'mk_compiler' is the version of the interface format, the commit, and the path, size
  and time of the running program. Two builds of one commit have the same version, but
  they can be different compilers.
* 'mk_interface' covers the old source hash and all usages. GHC checks
  these usages before reading the field. Only a matching source, layout
  and visible state can demand the payload of an individual function.
  The usual passes compute the tables and verdicts again. The cache
  supplies no equations or verdicts to an importer.
-}

-- | What must be the same for all definitions of the module.
-- See Note [Stored definitions].
data ModuleKey = ModuleKey
  { mk_compiler  :: !Fingerprint
  , mk_module    :: !Module
  , mk_interface :: !Fingerprint
  , mk_flags     :: !Fingerprint
  , mk_rest      :: !Fingerprint   -- ^ 'GHC.Tc.Reuse.State.sh_rest'
  } deriving Eq

-- | Identify the running compiler. See Note [Stored definitions].
compilerIdentity :: IO Fingerprint
compilerIdentity = do
    program <- getExecutablePath
    size    <- getFileSize program
    time    <- getModificationTime program
    pure (fingerprintString (show (hiVersion, cProjectVersion, cProjectGitCommitId, program, size, time)))

-- | Identify the compilation that made an interface. 'Nothing' if the interface has no
-- information for the recompilation check.
interfaceIdentity :: ModIface_ phase -> Maybe Fingerprint
interfaceIdentity iface = hash <$> mi_self_recomp_info iface
  where
    hash :: IfaceSelfRecomp -> Fingerprint
    hash = computeFingerprint putNameLiterally

-- | Write the key, the interfaces to load before a reuse, and the definitions.
writeDefinitions :: ModuleKey -> [Module] -> [StoredDefinition] -> IO BinData
writeDefinitions key loaded defs = do
    bh <- openBinMem 4096
    putWithUserData QuietBinIFace NormalCompression bh (key, loaded, defs)
    digest <- withBinBuffer bh (evaluate . checksum)
    putByteString bh digest
    handleData bh

-- | Check the field before reading any of its names or data.
readDefinitions :: NameCache -> BinData -> ModuleKey -> IO ([Module], [StoredDefinition])
readDefinitions name_cache (BinData size bytes) key
  | size <= checksum_size || expected /= checksum contents = pure ([], [])
  | otherwise = do
      decoded <- tryMost $ do
        bh <- unsafeUnpackBinBuffer contents
        (key', loaded, defs) <- getWithUserData name_cache bh
        if key' == key then (loaded, defs) <$ void (evaluate (length defs)) else pure ([], [])
      pure (either (const ([], [])) id decoded)
  where
    (contents, expected) = BS.splitAt (size - checksum_size) (BSI.fromForeignPtr bytes 0 size)

-- | Hash a stored definition, for -dcheck-reused-definitions.
definitionHash :: StoredDefinition -> Fingerprint
definitionHash = computeFingerprint putNameLiterally

checksum :: BS.ByteString -> BS.ByteString
checksum contents = BC.pack ("GHC definitions " ++ show (fingerprintByteString contents) ++ "\n")

checksum_size :: Int
checksum_size = BS.length (checksum BS.empty)   -- a fingerprint always has 32 digits

instance Binary ModuleKey where
  put_ bh (ModuleKey a b c d e) = put_ bh a >> put_ bh b >> put_ bh c >> put_ bh d >> put_ bh e
  get bh = ModuleKey <$> get bh <*> get bh <*> get bh <*> get bh <*> get bh

instance Binary StoredDefinition where
  put_ bh (StoredDefinition a b c d e f g) = do
    put_ bh a >> put_ bh b >> put_ bh c >> put_ bh d
    lazyPut bh (e, f, g)
  get bh = do
    def <- StoredDefinition <$> get bh <*> get bh <*> get bh <*> get bh
    ~(core, facts, uses) <- lazyGet bh
    pure $! def core facts uses

instance Binary StoredUses where
  put_ bh (StoredUses a b c d e f g h i j k) =
    put_ bh a >> put_ bh b >> put_ bh c >> put_ bh d >> put_ bh e >> put_ bh f >> put_ bh g >> put_ bh h
      >> put_ bh i >> put_ bh j >> put_ bh k
  get bh = StoredUses <$> get bh <*> get bh <*> get bh <*> get bh <*> get bh <*> get bh <*> get bh <*> get bh
                      <*> get bh <*> get bh <*> get bh

instance Binary SourceFacts where
  put_ bh (SourceFacts a b c d e f) = put_ bh a >> put_ bh b >> put_ bh c >> put_ bh d >> put_ bh e >> put_ bh f
  get bh = SourceFacts <$> get bh <*> get bh <*> get bh <*> get bh <*> get bh <*> get bh
