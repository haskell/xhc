{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-totality-pragmas #-}

module TotalityBootAssumeB where

import TotalityBootAssumeA (Tag (..))

{-# TRUSTED bootTrusted #-}
bootTrusted :: Int -> Int
bootTrusted n = bootTrusted (n + 1)

{-# TERMINATING bootTerm #-}
bootTerm :: Int -> Int
bootTerm n = bootTerm (n + 1)

tagZero :: Tag
tagZero = Tag 0
