{-# LANGUAGE DependentTypes #-}
module UnicodeExport (reflectMappedChar, upperLatin, upperAdlam) where

import qualified Data.Char
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.TypeLits (KnownChar, charVal)

-- | Reflect the result of a checked character mapping.
reflectMappedChar :: forall c uc. KnownChar uc => c :~: uc -> Char
reflectMappedChar Refl = charVal (Proxy @uc)

-- | Check the Unicode uppercase mapping for Latin small letter e with acute.
upperLatin :: Data.Char.toUpper 'é' :~: 'É'
upperLatin = Refl

-- | Check the Unicode uppercase mapping for Adlam small letter sha.
upperAdlam :: Data.Char.toUpper '\x1e943' :~: '\x1e921'
upperAdlam = Refl
