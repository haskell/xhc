{-# LANGUAGE DependentTypes #-}

-- fromCharHidden builds MkD Z VNil while hiding the nested promoted datatype
-- Vec; fromCharTele builds a constructor with a post-field telescope equality
-- binder. Neither may publish a character source table.
module CharCaseHiddenConMid where

import CharCaseHiddenConLib hiding (Vec)

fromCharHidden :: Char -> D
fromCharHidden 'a' = MkD Z VNil
fromCharHidden _   = MkD Z VNil

fromCharTele :: Char -> TeleD
fromCharTele 'a' = MkTele Z True
fromCharTele _   = MkTele Z False
