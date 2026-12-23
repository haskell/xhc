{-# LANGUAGE DependentTypes #-}
-- Build and match constructors with an equality context after the retained
-- field, from another module. The arguments are literals and variables.
module Main where

import RetainedFieldEqLib

-- Type patterns bind the type binders after the fields. Two equations
-- bind the binder with different names.
ixTagged :: Ix -> Int
ixTagged (MkIx Z @t q) = case (q :: Q Z t) of MkQ -> 0
ixTagged (MkIx n @u (_ :: Q n u)) = natToInt n

-- A kind signature on the type pattern mentions the field.
ixKind :: Ix -> Int
ixKind (MkIx n @(t :: Tag n) q) = case (q :: Q n t) of MkQ -> natToInt n

-- A constructor pattern on the field refines a later field type that
-- mentions the type binder.
ixZero :: Ix -> Bool
ixZero (MkIx Z q) = case q of MkQ -> True
ixZero _ = False

-- Match a required type binder after a field in the client.
reqText :: Req -> String
reqText (MkReq Z _ _ _) = "zero"
reqText (MkReq _ c y g) = g (y :: c)

tailTag :: Tail -> Int
tailTag (MkTail Z @t) = case (MkQ :: Q Z t) of MkQ -> 0
tailTag (MkTail n @u) = case (MkQ :: Q n u) of MkQ -> natToInt n

describe :: Cmp m n -> String
describe (LTNat z) = "LT " ++ show (natToInt (S z))
describe EQNat     = "EQ"
describe (GTNat z) = "GT " ++ show (natToInt (S z))

-- The client match uses the equalities that the interface supplies.
stretch :: foreach (n :: Nat) -> Vec (S Z) Char -> Vec n Char
stretch n xs = case cmp (S Z) n of
  LTNat z -> vappend xs (vcopies (S z) '-')
  EQNat   -> xs
  GTNat z -> vtake n (S z) xs

-- The match gives n ~ plus (S Z) (S z).
pad :: CmpA (S Z) n -> Vec n Char
pad (LTNatA z) = vappend ('a' :> V0) (vcopies (S z) '+')

-- The interior equality makes the vector non-empty.
frameHead :: Framed n -> Char
frameHead (Framed _ (c :> _)) = c

main = do
  putStrLn (describe (LTNat (S Z) :: Cmp Z (S (S Z))))
  putStrLn (describe (GTNat Z :: Cmp (S Z) Z))
  mapM_ (\(a, b) -> let m = intToNat a
                        n = intToNat b
                    in putStrLn (describe (cmp m n)))
        [(2, 5), (3, 3), (4, 1)]
  let four = intToNat 4 in putStrLn (vstr (procrustes '.' (S (S Z)) four ('a' :> 'b' :> V0)))
  mapM_ (\k -> let n = intToNat k in putStrLn (vstr (stretch n ('a' :> V0)))) [0, 1, 3]
  let two = intToNat 2 in putStrLn (vstr (pad (LTNatA two)))
  putStrLn [frameHead (Framed (S Z) ('x' :> 'y' :> V0))]
  let four = intToNat 4 in print (natToInt (ixSize (MkIx four @MkTag MkQ)))
  let two = intToNat 2 in print (natToInt (tailSize (MkTail two @MkTag)))
  let zero = intToNat 0 in print (ixTagged (MkIx zero @MkTag MkQ))
  let three = intToNat 3 in print (ixTagged (MkIx three @MkTag MkQ))
  let one = intToNat 1 in print (tailTag (MkTail one @MkTag))
  let zero = intToNat 0 in print (tailTag (MkTail zero @MkTag))
  let two = intToNat 2 in putStrLn (showReq (MkReq two Int 7 show))
  putStrLn (showReq (MkReq (S Z) Bool True show))
  putStrLn (reqText (MkReq Z Char 'c' show))
  let three = intToNat 3 in putStrLn (reqText (MkReq three String "s" id))
  let five = intToNat 5 in print (ixKind (MkIx five @MkTag MkQ))
  let zero = intToNat 0 in print (ixZero (MkIx zero @MkTag MkQ))
  let one = intToNat 1 in print (ixZero (MkIx one @MkTag MkQ))
