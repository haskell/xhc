{-# LANGUAGE DataKinds, DependentTypes #-}
module LocalInstWorkerRuleFail where

import Data.Type.Equality ((:~:)(Refl))

class C a where
  m :: a -> Bool

{-# NOINLINE myWorker #-}
myWorker :: Maybe Bool -> Bool
myWorker Nothing  = False
myWorker (Just x) = x

{-# RULES "myWorker/bogus" forall (x :: Maybe Bool). myWorker x = True #-}

instance C (Maybe Bool) where
  m = myWorker

callM :: Maybe Bool -> Bool
callM x = m x

bad :: callM Nothing :~: False
bad = Refl
