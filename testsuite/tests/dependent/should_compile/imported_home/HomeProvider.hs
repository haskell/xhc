{-# OPTIONS_GHC -O1 #-}
-- | A module without DependentTypes. Its unfolding gives the table of flipB.
module HomeProvider (flipB) where

flipB :: Bool -> Bool
flipB True = False
flipB False = True
{-# INLINE flipB #-}
