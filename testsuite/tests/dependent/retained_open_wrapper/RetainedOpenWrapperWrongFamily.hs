{-# LANGUAGE DependentTypes #-}
module RetainedOpenWrapperWrongFamily where

import Data.Proxy (Proxy)
data Ix (b :: Bool) = Token | Other
data Out (b :: Bool) (x :: Ix b) = Result

consume :: foreach (b :: Bool) -> foreach (x :: Ix b) -> Out b x
consume _ _ = Result

select :: foreach (b :: Bool) -> Ix b
select _ = Token

selectOther :: foreach (b :: Bool) -> Ix b
selectOther _ = Other

use :: foreach (b :: Bool) -> Out b (select b)
use b = consume b (selectOther b)

data At (b :: Bool) = Seen (Proxy (use b))
