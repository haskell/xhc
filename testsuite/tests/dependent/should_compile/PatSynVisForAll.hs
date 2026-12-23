{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE TypeApplications #-}

module PatSynVisForAll where

data T a where
  MkT :: forall a -> a -> T a

pattern P :: forall a -> a -> T a
pattern P a x = MkT a x

f1 :: T Int -> Int
f1 (P Int x) = x

f2 :: T a -> a
f2 (P t x) = x :: t

f3 :: T (Maybe Int) -> Maybe Int
f3 (P (Maybe b) x) = x :: Maybe b

f4 :: T Int -> Int
f4 (P (type Int) x) = x

f5 :: T Int -> Int
f5 (P _ x) = x

g1 :: Int -> T Int
g1 x = P Int x

g2 :: Int -> T Int
g2 = P (type Int)

-- Visible universal not bound by the RHS pattern.
data Box a = MkBox a

pattern PB :: forall a -> a -> Box a
pattern PB a x = MkBox x

pattern PB2 :: forall a -> a -> Box a
pattern PB2 a x = MkBox (x :: a)

usePB :: Box Int -> Int
usePB (PB Int x) = x

usePB2 :: Box a -> a
usePB2 (PB2 t x) = x :: t

buildPB :: Int -> Box Int
buildPB = PB Int

-- Visible existential.
data Some where
  MkSome :: forall a -> Show a => a -> Some

pattern Ex :: forall. () => forall a -> Show a => a -> Some
pattern Ex a v = MkSome a v

showEx :: Some -> String
showEx (Ex a v) = show (v :: a)

buildEx :: Some
buildEx = Ex Bool True

-- Visible existential bound via pattern signature on an invisible-forall constructor.
data SomeInvis where
  MkSomeInvis :: Show a => a -> SomeInvis

pattern ExSig :: forall. () => forall a -> Show a => a -> SomeInvis
pattern ExSig a v <- MkSomeInvis (v :: a)

showExSig :: SomeInvis -> String
showExSig (ExSig a v) = show (v :: a)

-- Phantom visible existential (preserved directly in implicit builder).
data Phantom where
  MkPh :: forall a -> Show a => Int -> Phantom

pattern PPh :: forall. () => forall a -> Show a => Int -> Phantom
pattern PPh a n = MkPh a n

buildPh :: Phantom
buildPh = PPh Bool 3

matchPh :: Phantom -> Int
matchPh (PPh _ n) = n

-- Mixed invisible and visible universals (with @a, without @a, and with @_).
data U a b where
  MkU :: forall a. forall b -> (a, b) -> U a b

pattern Q :: forall a. forall b -> (a, b) -> U a b
pattern Q @a b p = MkU @a b p

pattern QNoAt :: forall a. forall b -> (a, b) -> U a b
pattern QNoAt b p = MkU b p

pattern QWild :: forall a. forall b -> (a, b) -> U a b
pattern QWild @_ b p = MkU b p

buildQ :: U Int Bool
buildQ = Q @Int Bool (1, True)

matchQ :: U Int Bool -> (Int, Bool)
matchQ (Q @Int Bool p) = p

buildQNoAt :: U Int Bool
buildQNoAt = QNoAt @Int Bool (2, False)

buildQWild :: U Int Bool
buildQWild = QWild @Int Bool (3, True)

-- LHS (type a), _, and (type _) binder forms.
pattern PType :: forall a -> a -> T a
pattern PType (type a) x = MkT (type a) x

pattern PWild :: forall a -> a -> T a
pattern PWild _ x = MkT _ x

pattern PWildType :: forall a -> a -> T a
pattern PWildType (type _) x = MkT _ x

pattern ExWild :: forall. () => forall a -> Show a => a -> Some
pattern ExWild _ v <- MkSome _ v

buildPType :: Int -> T Int
buildPType = PType Int

buildPWild :: Int -> T Int
buildPWild = PWild Int

matchPWild :: T Int -> Int
matchPWild (PWild Int x) = x

matchExWild :: Some -> String
matchExWild (ExWild a v) = show (v :: a)

-- Visible universal followed by invisible universal.
data V a b where
  MkV :: forall a -> forall b. (a, b) -> V a b

pattern RVisInvis :: forall a -> forall b. (a, b) -> V a b
pattern RVisInvis a @b p = MkV a @b p

buildRVisInvis :: V Int Bool
buildRVisInvis = RVisInvis Int @Bool (4, True)

matchRVisInvis :: V Int Bool -> (Int, Bool)
matchRVisInvis (RVisInvis Int @Bool p) = p

-- Invisible universal with visible existential (without @a on the LHS).
data MixedBox a where
  MkMixed :: Show b => (a, b) -> MixedBox a

pattern MixedEx :: forall a. () => forall b -> Show b => (a, b) -> MixedBox a
pattern MixedEx b p <- MkMixed (p :: (a, b))

useMixedEx :: MixedBox Int -> String
useMixedEx (MixedEx b (_, y)) = show (y :: b)

-- Parenthesised higher-rank visible-forall result type is allowed.
pattern HRFun :: (forall a -> a -> a) -> (forall a -> a -> a)
pattern HRFun f = f

-- Explicitly bidirectional with a separate builder equation.
pattern ExB :: forall. () => forall a -> Show a => a -> Some
pattern ExB a v <- MkSome a v where
  ExB b w = MkSome b w

buildExB :: Some
buildExB = ExB Int 42

-- Both visible universal and visible existential.
data Pair a where
  MkPair :: forall a -> forall b -> (Eq a, Show b) => a -> b -> Pair a

pattern Both :: forall a -> Eq a => forall b -> Show b => a -> b -> Pair a
pattern Both a b x y = MkPair a b x y

useBoth :: Pair Int -> String
useBoth (Both Int b x y) = show (x == x) ++ ":" ++ show (y :: b)

buildBoth :: Pair Int
buildBoth = Both Int Bool 7 True
