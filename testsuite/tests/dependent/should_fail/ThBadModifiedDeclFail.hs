{-# LANGUAGE TemplateHaskell #-}

module ThBadModifiedDeclFail where

import Language.Haskell.TH

$(pure [ModifiedD [TupleT 0] (TySynD (mkName "S") [] (ConT ''Int))])
