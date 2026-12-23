{-# LANGUAGE ExplicitNamespaces, GADTs, PatternSynonyms, RequiredTypeArguments #-}
module PatSynInterleavedLib (T, U, data R, data S, data HRFun) where

data T a b where
  MkT :: forall a b -> Int -> a -> b -> T a b

pattern R :: Int -> forall a -> a -> forall b -> b -> T a b
pattern R n a x b y <- MkT a b n x y where
  R n a x b y = MkT a b n x y

data U a b where
  MkU :: forall a. forall b -> Int -> a -> b -> U a b

pattern S :: () => () => (Int -> forall a. forall b -> a -> b -> U a b)
pattern S n b x y = MkU b n x y

pattern HRFun :: (forall a -> a -> a) -> (forall a -> a -> a)
pattern HRFun f = f
