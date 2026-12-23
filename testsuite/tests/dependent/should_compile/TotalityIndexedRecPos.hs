{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
-- Check that an indexed GADT whose recursive constructor passes an eq_spec
-- structural subterm into a parameter that occurs negatively in another
-- constructor passes strict positivity checking.
module TotalityIndexedRecPos where

import Data.Kind (Type)

-- Minimal indexed GADT: a occurs left of an arrow in HCFn, and HCMapMaybe
-- passes the eq_spec subterms a and b from Maybe a and Maybe b.
data HC a b where
  HCFn       :: (a -> b) -> HC a b
  HCMapMaybe :: HC a b -> HC (Maybe a) (Maybe b)

-- Richer indexed GADT with several generative constructors and nested subterms.
data HCFull a b where
  HFFn        :: (a -> b) -> HCFull a b
  HFMapMaybe  :: HCFull a b -> HCFull (Maybe a) (Maybe b)
  HFMapList   :: HCFull a b -> HCFull [a] [b]
  HFMapPair   :: HCFull a b -> HCFull (e, a) (e, b)
  HFMapEither :: HCFull a b -> HCFull (Either e a) (Either e b)
  HFEitherFan :: HCFull a c -> HCFull b c -> HCFull (Either a b) c
  HFMapFn     :: HCFull a b -> HCFull (r -> a) (r -> b)
  HFMapNested :: HCFull (Maybe a) b -> HCFull (Maybe (Maybe a)) (Maybe b)

-- Swapping parameters is still positive on its own (while a recursive type
-- instantiating the swapped parameter negatively stays rejected).
data SwapGadt a b where
  SwapFn  :: (a -> b) -> SwapGadt a b
  SwapRec :: SwapGadt b a -> SwapGadt (Maybe a) (Maybe b)

{-# TOTAL evalHC #-}
evalHC :: HC a b -> a -> b
evalHC (HCFn f)       x        = f x
evalHC (HCMapMaybe _) Nothing  = Nothing
evalHC (HCMapMaybe h) (Just x) = Just (evalHC h x)

{-# TOTAL evalHCFull #-}
evalHCFull :: HCFull a b -> a -> b
evalHCFull (HFFn f)           x          = f x
evalHCFull (HFMapMaybe _)     Nothing    = Nothing
evalHCFull (HFMapMaybe h)     (Just x)   = Just (evalHCFull h x)
evalHCFull (HFMapList _)      []         = []
evalHCFull (HFMapList h)      (x : xs)   = evalHCFull h x : evalHCFull (HFMapList h) xs
evalHCFull (HFMapPair h)      (e, x)     = (e, evalHCFull h x)
evalHCFull (HFMapEither _)    (Left e)   = Left e
evalHCFull (HFMapEither h)    (Right x)  = Right (evalHCFull h x)
evalHCFull (HFEitherFan l _)  (Left x)   = evalHCFull l x
evalHCFull (HFEitherFan _ r)  (Right y)  = evalHCFull r y
evalHCFull (HFMapFn h)        g          = \r -> evalHCFull h (g r)
evalHCFull (HFMapNested _)    Nothing    = Nothing
evalHCFull (HFMapNested h)    (Just mx)  = Just (evalHCFull h mx)
