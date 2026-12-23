{-# LANGUAGE GADTs, PatternSynonyms, RequiredTypeArguments #-}
module PatSynVisForAllLateScopeFail where

data EqBox a where
  MkEqBox :: (a ~ Bool) => a -> Int -> EqBox a

pattern LateEq :: a -> (a ~ Bool) => Int -> EqBox a
pattern LateEq x n <- MkEqBox x n

-- The late equality (a ~ Bool) enters scope only after the first argument,
-- so matching True on the first argument must be rejected.
badScope :: EqBox a -> Int
badScope (LateEq True n) = n
badScope _               = 0

data EqVisBox a where
  MkEqVisBox :: forall b -> (a ~ Bool) => a -> b -> EqVisBox a

pattern LateVisEq :: a -> forall b -> (a ~ Bool) => b -> EqVisBox a
pattern LateVisEq x b y <- MkEqVisBox b x y

badVisScope :: EqVisBox a -> Int
badVisScope (LateVisEq True _ _) = 0
badVisScope _                    = 1
