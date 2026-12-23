{-# LANGUAGE DependentTypes, GADTs, LinearTypes, TemplateHaskell #-}
module Main where

import Control.Monad (unless)
import Data.List (isInfixOf)
import GHC.Types (Multiplicity (..))
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (liftTyped, manyName, oneName)

data Tag (b :: Bool) = Tag

data MBox (m :: Multiplicity) a where
  MBox :: a %m -> MBox m a

linear :: $(do
  ty <- [t| foreach (b %1 :: Bool) -> (Tag b, Bool) |]
  case ty of
    ForEachT Nothing _ (PromotedT mult) _ _
      | mult == oneName, "%1 ::" `isInfixOf` pprint ty -> pure ty
    _ -> fail (show ty))
linear b = (Tag, b)

invisible :: $(do
  ty <- [t| foreach {b :: Bool}. foreach (c :: Bool). Tag b -> Tag c -> (Bool, Bool) |]
  case ty of
    ForEachT (Just InferredSpec) _ (PromotedT m) _
      (ForEachT (Just SpecifiedSpec) _ (PromotedT n) _ _)
        | m == manyName, n == manyName, "foreach {" `isInfixOf` pprint ty -> pure ty
    _ -> fail (show ty))
invisible @c _ _ = (b, c)

variable :: $(do
  ty <- [t| forall (m :: Multiplicity). foreach (b %m :: Bool) -> Tag b -> MBox m Bool |]
  case ty of
    ForallT [KindedTV m SpecifiedSpec _] [] (ForEachT Nothing _ (VarT used) _ _)
      | m == used -> pure ty
    _ -> fail (show ty))
variable b _ = MBox b

$(pure [])

reifiedLinear :: $(do
  VarI _ ty _ <- reify 'linear
  case ty of
    ForEachT Nothing _ (PromotedT mult) _ _ | mult == oneName -> pure ty
    _ -> fail (show ty))
reifiedLinear b = (Tag, b)

reifiedInvisible :: $(do
  VarI _ ty _ <- reify 'invisible
  case ty of
    ForEachT (Just InferredSpec) _ _ _ (ForEachT (Just SpecifiedSpec) _ _ _ _) -> pure ty
    _ -> fail (show ty))
reifiedInvisible @c _ _ = (b, c)

reifiedVariable :: $(do
  VarI _ ty _ <- reify 'variable
  case ty of
    ForallT [KindedTV m SpecifiedSpec _] [] (ForEachT Nothing _ (VarT used) _ _)
      | m == used -> pure ty
    _ -> fail (show ty))
reifiedVariable b _ = MBox b

main :: IO ()
main = do
  let name = mkName "b"
      domain = ConT ''Bool
      body = AppT (ConT ''Tag) (IndexVarT name)
  shorthand <- runQ (forEachT BndrInvis name (pure domain) (pure body))
  unless (shorthand == ForEachT (Just SpecifiedSpec) name (PromotedT manyName) domain body) $
    fail (show shorthand)
  let lifted = $$(liftTyped (ForEachT (Just InferredSpec) (mkName "b") (PromotedT oneName) StarT StarT))
  unless (lifted == ForEachT (Just InferredSpec) name (PromotedT oneName) StarT StarT) $
    fail (show lifted)
  print (snd (reifiedLinear True))
  print (reifiedInvisible @False (Tag @True) Tag)
  case reifiedVariable @One False Tag of
    MBox b -> print b
