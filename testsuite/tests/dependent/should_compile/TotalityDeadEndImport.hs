{-# LANGUAGE DependentTypes #-}
-- Client importing an -O1-compiled total empty-case eliminator (absurd).
-- Totality checking must trust the recorded VerdictTotal rather than
-- rejecting absurd as CallsBottom via isDeadEndId.
module TotalityDeadEndImport where

import TotalityDeadEndImportProv (Void, absurd)

useAbsurd :: Void -> Bool
useAbsurd v = absurd v
