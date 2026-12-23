{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE TemplateHaskell #-}

module GAcoDTsQuoteFail where

import Language.Haskell.TH (Dec, Q)

declarations :: Q [Dec]
declarations = [d|
  data Stream where
    first :: Stream -> Bool
  producer :: () -> Stream
  first (producer _) = True
  |]
