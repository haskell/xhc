{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}

module PatSynVisForAllThLib where

import Language.Haskell.TH

hasVisForAll :: Type -> Bool
hasVisForAll (ForallVisT _ _) = True
hasVisForAll (ForallT _ _ t)  = hasVisForAll t
hasVisForAll _                = False

checkReify :: Name -> Q Exp
checkReify n = do
  info <- reify n
  case info of
    PatSynI _ ty -> if hasVisForAll ty then [| True |] else [| False |]
    _            -> fail ("Expected PatSynI for " ++ show n)

data T a where
  MkT :: forall a -> a -> T a

pattern P :: forall a -> a -> T a
pattern P a x = MkT a x

data Some where
  MkSome :: forall a -> Show a => a -> Some

pattern Ex :: forall. () => forall a -> Show a => a -> Some
pattern Ex a v = MkSome a v

data U a b where
  MkU :: forall a. forall b -> (a, b) -> U a b

data Pair a where
  MkPair :: forall a -> forall b -> Show b => a -> b -> Pair a

pattern QLib :: forall a. forall b -> (a, b) -> U a b
pattern QLib b p = MkU b p

pattern BothNoReqLib :: forall a -> () => forall b -> Show b => a -> b -> Pair a
pattern BothNoReqLib a b x y = MkPair a b x y

data Late a where
  MkLate :: forall a -> Int -> a -> Late a

pattern LateLib :: Int -> forall a -> a -> Late a
pattern LateLib n a x = MkLate a n x

data LateCtx a where
  MkLateCtx :: forall a -> Show a => Int -> a -> LateCtx a

pattern LateCtxLib :: Int -> forall a -> Show a => a -> LateCtx a
pattern LateCtxLib n a x = MkLateCtx a n x

data LateShowBox where
  MkLateShowBox :: forall a -> Show a => Int -> a -> LateShowBox

pattern LateExCtxLib :: Int -> forall a -> Show a => a -> LateShowBox
pattern LateExCtxLib n a x = MkLateShowBox a n x

pattern HigherLib :: (forall a -> a -> a) -> (forall a -> a -> a)
pattern HigherLib f = f
