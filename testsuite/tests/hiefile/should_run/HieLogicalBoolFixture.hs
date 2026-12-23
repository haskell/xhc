{-# LANGUAGE LogicalTypes #-}

module HieLogicalBoolFixture where

ordinary :: Bool -> Bool
ordinary x = x

logical :: Bool %L -> Bool
logical x = x
