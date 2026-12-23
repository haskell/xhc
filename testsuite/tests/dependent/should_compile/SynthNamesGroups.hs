{-# LANGUAGE DependentTypes #-}
-- Each function keeps the type of its own group.
module SynthNamesGroups where

import Data.Proxy (Proxy (..))
import SynthNamesGroupsLib

int :: Proxy Int
int = caseInt (Proxy :: Proxy True)

char :: Proxy Char
char = caseChar (Proxy :: Proxy True)

int' :: Proxy Int
int' = localInt (Proxy :: Proxy True)

char' :: Proxy Char
char' = localChar (Proxy :: Proxy True)
