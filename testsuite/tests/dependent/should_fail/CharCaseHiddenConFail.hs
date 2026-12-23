{-# LANGUAGE DependentTypes #-}

module CharCaseHiddenConFail where

import Data.Type.Equality ((:~:) (Refl))
import CharCaseHiddenConLib
import CharCaseHiddenConMid

checkHidden :: fromCharHidden 'a' :~: MkD Z VNil
checkHidden = Refl

checkTele :: fromCharTele 'a' :~: MkTele Z True
checkTele = Refl
