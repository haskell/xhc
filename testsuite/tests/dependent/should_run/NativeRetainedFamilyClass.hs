{-# LANGUAGE DependentTypes #-}
module Main (main) where

import NativeRetainedFamilyClassProvider

data Tagged = Tagged Int

instance Show Tagged where
  show (Tagged n) = "tag:" ++ show n

{-# NOINLINE render #-}
render :: Slot (Maybe a) -> (Bool, String)
render (Put b x) = (b, show x)

{-# NOINLINE flagOnly #-}
flagOnly :: Slot (Maybe a) -> Bool
flagOnly (Put b _) = b

main :: IO ()
main = print (render (put False (21 :: Int)),
              render (Put True (Tagged 22)),
              flagOnly (put True (error "ordinary payload forced" :: Tagged)))
