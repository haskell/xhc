{-# LANGUAGE DependentTypes #-}

-- The interface of the class, and the verdict of an imported instance, reject
-- the same proofs as in TotalityClassPositivityFail.
module TotalityClassPositivityModFail where

import TotalityClassPositivityModFailClass
import TotalityClassPositivityModFailInst

-- The instance comes from another module.
{-# TOTAL badImported #-}
badImported :: Falso
badImported = f (C f :: T Into Falso)

-- The instance is local. The class and the datatype come from another module.
instance K S where k s = s

e :: K a => a -> Falso
e x = case k x of D h -> h x

{-# TOTAL badLocal #-}
badLocal :: Falso
badLocal = e (D e)
