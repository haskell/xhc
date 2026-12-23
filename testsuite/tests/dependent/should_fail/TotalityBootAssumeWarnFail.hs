{-# LANGUAGE DependentTypes #-}

-- | Discharging a pending boot dependency must propagate TRUSTED and
-- TERMINATING assumptions so -Werror=totality-pragmas reports both.
module TotalityBootAssumeWarnFail where

import TotalityBootAssumeA (Tag (..), callTerm, callTrusted)
import TotalityBootAssumeB (tagZero)

warnTrusted :: Int
warnTrusted = callTrusted tagZero

warnTerm :: Int
warnTerm = callTerm tagZero
