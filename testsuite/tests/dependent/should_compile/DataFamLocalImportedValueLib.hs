{-# LANGUAGE TypeFamilies #-}
module DataFamLocalImportedValueLib where

data family DF a

lib :: Maybe (DF Bool)
lib = Nothing
