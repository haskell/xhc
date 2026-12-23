{-# LANGUAGE GAcoDTs, DependentTypes #-}
module GAcoDTsLocalObservationType where
data C where
  item = Bool
  obs :: C -> item
