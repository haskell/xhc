{-# LANGUAGE DependentTypes, GADTs, MagicHash, TemplateHaskell, UnboxedSums #-}
{-# LANGUAGE UnliftedDatatypes, UnliftedNewtypes #-}
module Provider
  ( Binary, Ternary, LeftTrue, RightTrue, SourceLeft, SourceRight
  , SumData(WrapData), LeftData, RightData
  , SumNewtype(WrapNewtype), LeftNewtype, RightNewtype
  ) where

import GHC.Exts (Int#, UnliftedType)
import Language.Haskell.TH (Type(AppT, PromotedT))
import Language.Haskell.TH.Syntax (mkNameG_d)

type Binary = (# Bool | Bool #)
type Ternary = (# Bool | Int# | Bool #)

-- Template Haskell supplies the exact names of the wired-in sum constructors.
type LeftTrue :: (# Bool | Bool #)
type LeftTrue = $(pure (AppT (PromotedT (mkNameG_d "ghc-internal" "GHC.Internal.Types" "(# _| #)")) (PromotedT 'True)))

type RightTrue :: (# Bool | Bool #)
type RightTrue = $(pure (AppT (PromotedT (mkNameG_d "ghc-internal" "GHC.Internal.Types" "(# |_ #)")) (PromotedT 'True)))

type SourceLeft :: (# Bool | Bool #)
type SourceLeft = (# True | #)

type SourceRight :: (# Bool | Bool #)
type SourceRight = (# | True #)

data SumData :: UnliftedType where
  WrapData :: (# Bool | Bool #) -> SumData

newtype SumNewtype = WrapNewtype (# Bool | Bool #)

type LeftData :: SumData
type LeftData = 'WrapData LeftTrue

type RightData :: SumData
type RightData = 'WrapData RightTrue

type LeftNewtype :: SumNewtype
type LeftNewtype = 'WrapNewtype LeftTrue

type RightNewtype :: SumNewtype
type RightNewtype = 'WrapNewtype RightTrue
