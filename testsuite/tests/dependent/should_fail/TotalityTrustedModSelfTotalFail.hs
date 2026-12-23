{-# LANGUAGE DependentTypes #-}

-- | Strict TOTAL inside a TRUSTED module must still fail.
module TotalityTrustedModSelfTotalFail {-# TRUSTED #-} where

{-# TOTAL insideTrusted #-}
insideTrusted :: Int -> Int
insideTrusted x = x
