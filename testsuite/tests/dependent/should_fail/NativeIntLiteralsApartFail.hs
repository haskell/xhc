{-# LANGUAGE DependentTypes #-}
module NativeIntLiteralsApartFail where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))

-- Different Int numerals are apart.
bad :: (3 :: Int) :~: 4
bad = Refl

fi :: foreach (n :: Int) -> Proxy n -> Int
fi n _ = n

-- The retained index 3 is not the index 4.
wrong :: Int
wrong = fi 3 (Proxy :: Proxy (4 :: Int))
