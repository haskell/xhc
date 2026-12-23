{-# LANGUAGE DependentTypes, TemplateHaskell #-}
-- Reify constructors with telescope binders between or after their
-- retained fields in the form of a quote, and splice a copy.
module Main where

import Language.Haskell.TH hiding (Q)
import Language.Haskell.TH.Syntax (RetainedGadtArg(..))
import RetainedFieldTeleReifyLib

$(do
  let shape GadtIndexArg{}      = "index"
      shape GadtValueArg{}      = "field"
      shape GadtInvisibleArgs{} = "forall"
      shape GadtRequiredArgs{}  = "forall->"
      shape GadtContextArgs{}   = "context"
      -- The fields before the first telescope binder are arguments. The
      -- rest is one Type, as in a quote.
      copy parent con expected = do
        let parent' = mkName (nameBase parent ++ "2")
            con'    = mkName (nameBase con ++ "2")
            rename (ConT n) | n == parent = ConT parent'
            rename (AppT f a) = AppT (rename f) (rename a)
            rename (ForallT bs ctx t) = ForallT bs (map rename ctx) (rename t)
            rename (ForallVisT bs t) = ForallVisT bs (rename t)
            rename (ForallMatchT m t) = ForallMatchT m (rename t)
            rename (ForEachT spec n mult k t) = ForEachT spec n mult k (rename t)
            rename ty = ty
            go (ForallMatchC m c) = ForallMatchC m <$> go c
            go (ForallC bs ctx c) = ForallC bs ctx <$> go c
            go (RetainedGadtC [_] args result)
              | map shape args == expected = pure (RetainedGadtC [con'] args (rename result))
            go c = fail (show c)
        info <- reify parent
        case info of
          TyConI (DataD ctx _ bs k [c] ds) -> do
            c' <- go c
            pure (DataD ctx parent' bs k [c'] ds)
          _ -> fail (show info)
  sequence [ copy ''Ix 'MkIx ["index"]
           , copy ''W 'MkW ["index"]
           , copy ''E 'MkE ["index"]
           , copy ''W3 'MkW3 ["index"]
           , copy ''F 'MkF ["field", "index"]
           , copy ''T2 'MkT2 ["index", "field"] ])

ix2 :: Ix2 -> Int
ix2 (MkIx2 n @t q) = case (q :: Q n t) of MkQ -> natToInt n

w2 :: W2 -> String
w2 (MkW2 n b x f) = show (natToInt n) ++ f (x :: b)

mkE2 :: foreach (n :: Nat) -> E2 (S n)
mkE2 n = MkE2 n MkBox

e2 :: E2 m -> Int
e2 (MkE2 n MkBox) = natToInt n

w32 :: W32 m -> String
w32 (MkW32 n b x) = show (natToInt n)

mkW32 :: foreach (n :: Nat) -> W32 n
mkW32 n = MkW32 n Char 'w'

mkT22 :: foreach (n :: Nat) -> T22 (S n)
mkT22 n = MkT22 n MkBox

t22 :: T22 m -> Int
t22 (MkT22 n MkBox) = natToInt n

f2 :: F2 -> Int
f2 (MkF2 i n @t q) = case (q :: Q n t) of MkQ -> i + natToInt n

main = do
  let two = S (S Z)
  print (ix2 (MkIx2 two @MkTag MkQ))
  putStrLn (w2 (MkW2 two Bool True show))
  print (e2 (mkE2 two))
  putStrLn (w32 (mkW32 two))
  print (f2 (MkF2 40 two @MkTag MkQ))
  print (t22 (mkT22 two))
