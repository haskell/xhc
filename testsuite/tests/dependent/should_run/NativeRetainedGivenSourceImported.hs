{-# LANGUAGE DataKinds, DependentTypes, GADTs, ListTuplePuns, TypeApplications, TypeOperators #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import qualified NativeRetainedPolyAndInlineGadtProvider as P

-- The Given 'c ~ CHole' fixes the retained argument of the imported
-- function 'plug'. Then 'plug CHole t' reduces to 't'.
plugHoleId :: forall (t :: P.UTerm 'P.Zero).
              foreach (c :: P.UCtx 'P.Zero 'P.Zero) ->
              (c ~ 'P.CHole) =>
              P.plug c t :~: t
plugHoleId _ = Refl

main :: IO ()
main = case plugHoleId @('P.ULam ('P.UVar 'P.FZ)) P.CHole of
  Refl -> putStrLn "ok"
