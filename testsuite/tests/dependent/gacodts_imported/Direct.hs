{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE StrictData, NoLazyFieldAnnotations #-}

module Direct (positive, badTail) where

import Provider (Stream(Cons), hd, tl)

{-# NOINLINE positive #-}
positive :: Bool -> Stream Bool
hd (positive b) = b
tl (positive b) = positive (not b)

{-# NOINLINE badTail #-}
badTail :: () -> Stream Bool
hd (badTail _) = True
tl (badTail _) = error "independent tail"
