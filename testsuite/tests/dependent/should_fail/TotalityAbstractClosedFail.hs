{-# LANGUAGE DependentTypes #-}
-- Check that an abstract closed type family imported via {-# SOURCE #-}
-- (CTF_Abstract) stays opaque in strict-positivity checking.
module TotalityAbstractClosedFail where

import {-# SOURCE #-} TotalityAbstractClosedBoot (AbsClosed)

data BadAbstract = MkBadAbstract (AbsClosed Int)
