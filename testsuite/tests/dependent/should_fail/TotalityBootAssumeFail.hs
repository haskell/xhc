{-# LANGUAGE DependentTypes #-}

-- | Discharging a pending boot dependency must propagate TRUSTED and
-- TERMINATING assumptions so strict TOTAL fails and -Werror=totality-pragmas
-- reports them.
module TotalityBootAssumeFail where

import TotalityBootAssumeA (Tag (..), callTerm, callTrusted)
import TotalityBootAssumeB (tagZero)

{-# TOTAL strictTrusted #-}
strictTrusted :: Int
strictTrusted = callTrusted tagZero

{-# TOTAL strictTerm #-}
strictTerm :: Int
strictTerm = callTerm tagZero

warnTrusted :: Tag -> Int
warnTrusted t = callTrusted t

warnTerm :: Tag -> Int
warnTerm t = callTerm t
