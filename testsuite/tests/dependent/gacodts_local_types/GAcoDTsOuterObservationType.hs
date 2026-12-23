{-# LANGUAGE GAcoDTs, DependentTypes #-}
module GAcoDTsOuterObservationType where
type Item = Bool
data C where
  obs :: C -> Item
