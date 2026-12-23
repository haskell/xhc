{-# LANGUAGE DependentTypes #-}

-- Check that -fwrite-totality does not panic when an exported binding is
-- non-total because it calls an unexported helper.
module WriteTotalityUnexported (pub (..)) where

data N = Z | S N

priv :: N -> N
priv n = priv n

pub :: N -> N
pub n = priv n
