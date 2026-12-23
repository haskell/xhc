{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NoRankNTypes #-}

module OrdinaryRankNReject where

data Ordinary = Ordinary (forall a. a -> a)
