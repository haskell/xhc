{-# LANGUAGE TemplateHaskell #-}

module ThBadClassMethodHeaderFail where

import Language.Haskell.TH

$(pure [ClassMethodHeaderD [] (SigD (mkName "f") (ConT ''Int))])
