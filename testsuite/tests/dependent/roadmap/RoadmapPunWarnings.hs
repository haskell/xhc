-- Roadmap card pun-warnings: -Wpun-bindings reports data T = T, and -Wpun-uses reports a use that depends on two namespaces (as errors with -Werror).
-- Expected: GHC rejects this module with the diagnostic code in the .stderr file.
{-# LANGUAGE DataKinds #-}
module RoadmapPunWarnings where

import Data.Proxy (Proxy (Proxy))

data T = T

p :: Proxy T
p = Proxy
