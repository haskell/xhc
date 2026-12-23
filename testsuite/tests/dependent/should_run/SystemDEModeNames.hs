{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.TerminationMode (L, P, TerminationMode (Logical, Programmatic))
import SystemDEModeNamesProvider (Tagged (..), legacy, logical, programmatic)
import Type.Reflection (SomeTypeRep (..), typeRep, typeRepKind, typeRepTyCon, tyConModule)

logicalAlias :: L :~: Logical
logicalAlias = Refl

programmaticAlias :: P :~: Programmatic
programmaticAlias = Refl

logicalTag :: Tagged Logical -> Int
logicalTag (Tagged n) = n

programmaticTag :: Tagged Programmatic -> Int
programmaticTag (Tagged n) = n

modeReps :: Bool
modeReps =
  typeRepKind (typeRep @Logical) == typeRep @TerminationMode
    && typeRepKind (typeRep @Programmatic) == typeRep @TerminationMode
    && tyConModule (typeRepTyCon (typeRep @TerminationMode)) == "GHC.Internal.Types"
    && SomeTypeRep (typeRep @Logical) /= SomeTypeRep (typeRep @Programmatic)

main :: IO ()
main =
  case (logicalAlias, programmaticAlias) of
    (Refl, Refl)
      | modeReps -> do
          print (logicalTag logical, programmaticTag programmatic)
          print legacy
    _ -> fail "unexpected termination mode representation"
