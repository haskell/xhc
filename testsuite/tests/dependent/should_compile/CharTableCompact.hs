{-# LANGUAGE DependentTypes #-}
module CharTableCompact where

import Data.Type.Equality ((:~:) (..))
import CharTableCompactDef (mapChar (..), isMapped (..))

-- Forwarded alias preserves nominal character table behavior.
aliasMap :: Char -> Char
aliasMap = mapChar

pAscii :: mapChar 'a' :~: 'A'
pAscii = Refl

pLatin :: mapChar '\x00e9' :~: '\x00c9'
pLatin = Refl

pGreek :: mapChar '\x03bf' :~: '\x039f'
pGreek = Refl

pDefault :: mapChar '!' :~: '!'
pDefault = Refl

pAlias :: aliasMap 'z' :~: 'Z'
pAlias = Refl

pEnumHit :: isMapped '9' :~: True
pEnumHit = Refl

pEnumMiss :: isMapped '~' :~: False
pEnumMiss = Refl
