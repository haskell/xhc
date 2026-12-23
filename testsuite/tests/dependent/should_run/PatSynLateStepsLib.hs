{-# LANGUAGE ExplicitNamespaces, GADTs, PatternSynonyms, RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables, TypeAbstractions, TypeApplications, ViewPatterns #-}
module PatSynLateStepsLib
  ( T (..)
  , Box (..)
  , ShowBox (..)
  , InvisShowBox (..)
  , EqAfterBox (..)
  , EqBox (..)
  , Pair (..)
  , PairT (..)
  , data Context
  , data ContextAlias
  , data LateEx
  , data LateExCtx
  , data LateEq
  , data LateMix
  , data LateMulti
  , data LeadVisLateCtx
  , data LateInvisEx
  , data PureLateCtx
  , data QualRes
  ) where

data T a where
  MkT :: forall a -> Show a => Int -> a -> T a

-- Late universal with late provided context.
pattern Context :: Int -> forall a -> Show a => a -> T a
pattern Context n a x = MkT a n x

-- Implicitly bidirectional synonym built on top of an interleaved synonym.
pattern ContextAlias :: Int -> forall a -> Show a => a -> T a
pattern ContextAlias n a x = Context n a x

-- Late visible existential without context.
data Box where
  MkBox :: forall a -> Int -> a -> Box

pattern LateEx :: Int -> forall a -> a -> Box
pattern LateEx n a x = MkBox a n x

-- Late visible existential with late provided context.
data ShowBox where
  MkShowBox :: forall a -> Show a => Int -> a -> ShowBox

pattern LateExCtx :: Int -> forall a -> Show a => a -> ShowBox
pattern LateExCtx n a x = MkShowBox a n x

-- Late equality provided context.
data EqAfterBox a where
  MkEqAfterBox :: (a ~ Bool) => Int -> a -> EqAfterBox a

pattern LateEq :: Int -> forall a -> (a ~ Bool) => a -> EqAfterBox a
pattern LateEq n a x = MkEqAfterBox n x

-- Pure late provided context without a late forall.
data EqBox a where
  MkEqBox :: (a ~ Bool) => a -> Int -> EqBox a

pattern PureLateCtx :: a -> (a ~ Bool) => Int -> EqBox a
pattern PureLateCtx x n = MkEqBox x n

-- Mixed late universal and late existential in a single forall with context.
data PairT a where
  MkPairT :: forall a -> forall b -> (Eq a, Show b) => Int -> (a, b) -> PairT a

pattern LateMix :: Int -> forall a b -> (Eq a, Show b) => (a, b) -> PairT a
pattern LateMix n a b p = MkPairT a b n p

-- Multiple interleaved late groups and contexts.
data Pair a where
  MkPair :: forall a -> forall b -> (Eq a, Show b) => Int -> a -> b -> Pair a

pattern LateMulti :: Int -> forall a -> Eq a => a -> forall b -> Show b => b -> Pair a
pattern LateMulti n a x b y = MkPair a b n x y

-- Leading visible forall with a late provided context (no late visible forall).
pattern LeadVisLateCtx :: forall a -> Int -> Show a => a -> T a
pattern LeadVisLateCtx a n x = MkT a n x

-- Late invisible existential with a late provided context (no visible forall).
data InvisShowBox where
  MkInvisShowBox :: forall a. Show a => Int -> a -> InvisShowBox

pattern LateInvisEx :: Int -> forall a. Show a => a -> InvisShowBox
pattern LateInvisEx n x = MkInvisShowBox n x

-- Arity-1 qualified result type stays a qualified result (not split as late context).
qualView :: (Show a => a -> a) -> Int
qualView _ = 1

pattern QualRes :: Int -> Show a => a -> a
pattern QualRes n <- (qualView -> n)
