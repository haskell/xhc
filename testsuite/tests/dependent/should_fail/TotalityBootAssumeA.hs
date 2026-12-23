{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-non-total #-}

module TotalityBootAssumeA where

import {-# SOURCE #-} TotalityBootAssumeB (bootTerm, bootTrusted)

data Tag = Tag Int

callTrusted :: Tag -> Int
callTrusted (Tag n) = bootTrusted n

callTerm :: Tag -> Int
callTerm (Tag n) = bootTerm n
