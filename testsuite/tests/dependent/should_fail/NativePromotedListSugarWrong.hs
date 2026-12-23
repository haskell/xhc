{-# LANGUAGE CPP, DependentTypes, NoListTuplePuns #-}
module NativePromotedListSugarWrong where

import Data.Type.Equality ((:~:)(Refl))
#if defined(WRONG_NEUTRAL_GUARD)
import Data.Proxy (Proxy)
#endif

#if defined(WRONG_RANGE)
wrong :: [True, False .. False] :~: [False,True]
#elif defined(WRONG_COMPREHENSION)
wrong :: [b | b <- [False,True], b] :~: [False]
#elif defined(WRONG_NEUTRAL_GUARD)
wrong :: forall (b :: Bool). Proxy b -> [x | Just x <- [Just b], x] :~: []
#else
#error Select a wrong endpoint
#endif
#if defined(WRONG_NEUTRAL_GUARD)
wrong _ = Refl
#else
wrong = Refl
#endif
