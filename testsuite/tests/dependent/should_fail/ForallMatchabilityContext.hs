{-# LANGUAGE DependentTypes #-}
-- A constructor context does not supply evidence for the matchability
-- annotation of a later forall group. See Note [Constructor telescope
-- contexts] in GHC.Hs.Decls.
module ForallMatchabilityContext where

import GHC.Matchability (Matchability (..), U)

data T4 where
  MkT4 :: forall (m :: Matchability). (m ~ U) => forall a. @m a -> T4

data T5 where
  MkT5 :: forall (m :: Matchability). (m ~ U) => Int -> forall a. @m a -> T5
