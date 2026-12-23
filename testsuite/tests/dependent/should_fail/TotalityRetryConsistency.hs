{-# LANGUAGE DependentTypes #-}
-- Check that calling GHC.Conc.Sync.retry produces the exact same recorded
-- totality verdict at -O0 and -O1 (not overridden by -O1 strictness info).
module TotalityRetryConsistency where

import GHC.Conc.Sync (STM, retry)

{-# TOTAL stmRetry #-}
stmRetry :: STM a
stmRetry = retry
