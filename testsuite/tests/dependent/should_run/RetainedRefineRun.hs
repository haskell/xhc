{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}
-- Another module uses the laws of RetainedCaseRefine. At -O1 and above the
-- unfoldings of the laws carry the branch proofs through the interface.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib
import RetainedCaseRefine (lawTm, lawTmE, isVarShiftE)

closed :: Bool
closed = let t = Con (S Z) (ACons (Var Z) (ACons (Var Z) ANil)) :: Tm Z
         in case lawTm t of Refl -> True

main :: IO ()
main = do
  print closed
  let u = Con Z ANil :: Tm Z
  case lawTmE u of Refl -> putStrLn "equations"
  -- The branch proof does not force the fields of the scrutinee.
  let w = Con Z undefined :: Tm Z
  case isVarShiftE w of Refl -> putStrLn "lazy"
