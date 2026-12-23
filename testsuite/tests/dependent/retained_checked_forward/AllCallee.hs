{-# LANGUAGE DependentTypes #-}
module AllCallee (Ix (..), Out (..), Tag (..), produceAll (..), tag (..)) where

data Ix (b :: Bool) where
    Token :: Bool -> Ix b

data Out (b :: Bool) (x :: Ix b) where
    Result :: Bool -> Out b x

data Tag (b :: Bool) where
    Mark :: Bool -> Tag b

produceAll :: forall (b :: Bool). foreach (v :: Ix b) -> Ix b -> Out b v
produceAll _ (Token payload) = Result payload

tag :: forall (b :: Bool). Ix b -> Tag b
tag (Token payload) = Mark payload
