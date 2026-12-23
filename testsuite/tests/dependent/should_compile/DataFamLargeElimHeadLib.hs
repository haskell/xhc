{-# LANGUAGE DependentTypes, TypeFamilies #-}

-- A data family without instances. DataFamLargeElimHead declares an
-- instance.
module DataFamLargeElimHeadLib where

data family DF a
