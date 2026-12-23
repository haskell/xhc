{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
{-# LANGUAGE TypeOperators #-}
module PromotedRetainedCon where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:)(..))
import PromotedRetainedConLib

unSingleOk :: UnSingle PromSingle :~: 'S 'Z
unSingleOk = Refl

unWrapOk :: UnWrap PromWrap :~: 'S ('S 'Z)
unWrapOk = Refl

lt01Ok :: ('LTNatA 'Z :: CmpA 'Z ('S 'Z)) :~: PromLT01
lt01Ok = Refl

lt13Ok :: ('LTNatA ('S 'Z) :: CmpA ('S 'Z) ('S ('S ('S 'Z)))) :~: PromLT13
lt13Ok = Refl

iBoxOk :: ('MkIBox ('S 'Z) 'Proxy :: IndexedBox ('S 'Z)) :~: PromIBox
iBoxOk = Refl

clientProxy :: Proxy ('LTNatA 'Z :: CmpA ('S 'Z) ('S ('S 'Z)))
clientProxy = Proxy
