{-# LANGUAGE DependentTypes #-}
module RetainedResultTransportWrong where

import RetainedResultTransportTypes

-- The two indices share the same kind after transport.
wrong :: At (S (S Z)) (FS (FZ @Z))
wrong = At (S (S Z)) (type (FZ @(S Z)))
