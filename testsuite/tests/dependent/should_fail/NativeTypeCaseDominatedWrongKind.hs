{-# LANGUAGE DataKinds, DependentTypes, ListTuplePuns, GADTs, Modifiers, PolyKinds, TypeFamilies #-}
module NativeTypeCaseDominatedWrongKind where
import Data.Kind (Type)
import GHC.Matchability (U)

type Bad = ((\d -> case d of
  Just _ -> Int
  Just (Just _) -> 'True
  Nothing -> Char) :: forall k. @U Maybe (Maybe k) %U -> Type)
