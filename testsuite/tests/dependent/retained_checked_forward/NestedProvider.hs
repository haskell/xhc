{-# LANGUAGE DependentTypes #-}
module NestedProvider (Ix (..), Out (..), Indexed (..),
                       bitId (..), invert (..), seed (..), produce (..), producePair (..),
                       flipBit (..), pickIndexed (..), pickPhantom (..)) where

data Ix (b :: Bool) where
    Token :: Bool -> Bool -> Ix b

data Out (b :: Bool) where
    Result :: Bool -> Bool -> Out b

data Indexed (b :: Bool) where
    FalseIndexed :: Bool -> Indexed False
    TrueIndexed :: Bool -> Indexed True

bitId :: Bool -> Bool
bitId False = False
bitId True = True

{-# NOINLINE invert #-}
invert :: forall (b :: Bool). Ix b -> Ix b
invert (Token False mark) = Token True mark
invert (Token True mark) = Token False mark

{-# NOINLINE seed #-}
seed :: forall (b :: Bool). Ix b -> Ix b
seed (Token payload False) = Token payload True
seed (Token payload True) = Token payload False

{-# NOINLINE produce #-}
produce :: forall (b :: Bool). Ix b -> Out b
produce (Token payload mark) = Result payload mark

{-# NOINLINE producePair #-}
producePair :: forall (b :: Bool). Ix b -> Ix b -> Out b
producePair (Token left _) (Token right _) = Result left right

{-# NOINLINE flipBit #-}
flipBit :: Bool -> Bool
flipBit False = True
flipBit True = False

{-# NOINLINE pickIndexed #-}
pickIndexed :: foreach (b :: Bool) -> Bool -> Indexed b
pickIndexed False value = FalseIndexed value
pickIndexed True value = TrueIndexed value

{-# NOINLINE pickPhantom #-}
pickPhantom :: foreach (b :: Bool) -> Bool -> Out b
pickPhantom False value = Result value False
pickPhantom True value = Result value True
