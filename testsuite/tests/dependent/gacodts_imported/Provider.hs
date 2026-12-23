{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE StrictData, NoLazyFieldAnnotations #-}

module Provider (Stream(Cons), hd, tl, Sealed, first, rest) where

data Stream a where
  Cons :: a -> Stream a -> Stream a
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

data Sealed a where
  Seal :: a -> Sealed a -> Sealed a
  first :: Sealed a -> a
  rest :: Sealed a -> Sealed a
