{-# LANGUAGE EmptyCase #-}
-- Provider compiled at -O1 with -fwrite-totality: absurd has a bottoming
-- demand signature (isDeadEndId) at -O1, yet is verified total.
module TotalityDeadEndImportProv where

data Void

absurd :: Void -> a
absurd v = case v of {}
