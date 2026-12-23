{-# LANGUAGE DataKinds, ExplicitForAll, RankNTypes #-}
module ForallMatchabilityEmpty where
import GHC.Matchability (U)
bad :: forall . @U Int -> Int
bad x = x
