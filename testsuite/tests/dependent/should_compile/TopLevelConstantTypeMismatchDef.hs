{-# LANGUAGE DependentTypes #-}

-- Provider module exporting 0-ary top-level constants both with and without
-- body export.
module TopLevelConstantTypeMismatchDef (B (..), c (..), d) where

data B = X | Y

c :: B
c = X

d :: B
d = Y
