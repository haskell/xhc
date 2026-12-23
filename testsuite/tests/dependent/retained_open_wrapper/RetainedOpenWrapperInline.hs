{-# LANGUAGE DependentTypes #-}
module RetainedOpenWrapperInline where

import Data.Proxy (Proxy)
data Ix (b :: Bool) = Token
data Out (b :: Bool) (x :: Ix b) = Result

consume :: foreach (b :: Bool) -> foreach (x :: Ix b) -> Out b x
consume _ _ = Result

select :: foreach (b :: Bool) -> Ix b
select _ = Token

use :: foreach (b :: Bool) -> Out b (select b)
use b = consume b (select b)

data At (b :: Bool) = Seen (Proxy (consume b (select b)))
