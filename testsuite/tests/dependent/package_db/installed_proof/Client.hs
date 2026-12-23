{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeApplications #-}

module Client where

import Claim (claim)
import Data.Type.Equality ((:~:))

result :: False :~: True
result = claim @False
