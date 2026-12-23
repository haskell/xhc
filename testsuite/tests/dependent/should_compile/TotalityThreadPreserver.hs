module TotalityThreadPreserver
  ( Nat(..), growTag
  , peel, permute, rankedPeel, rankedAgain
  , badPeel, badPermute, castLike, checkKind
  ) where

data Nat = Z | S Nat

growTag :: Nat -> Bool
growTag Z = False
growTag (S _) = True

-- A rotation and a swap generate all 7! permutations. The round trip
-- decreases the minimum of the seven Nat arguments.
peel :: Bool -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
peel False (S a) (S b) (S c) (S d) (S e) (S f) (S g) =
  permute (growTag a) b c d e f g a
peel True  (S a) (S b) (S c) (S d) (S e) (S f) (S g) =
  permute (growTag a) b a c d e f g
peel _ _ _ _ _ _ _ _ = Z

permute :: Bool -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
permute tag a b c d e f g = peel tag a b c d e f g

nextMode :: Nat -> Maybe Bool
nextMode Z = Nothing
nextMode (S a) = Just (growTag a)

-- The unchanged anchor prevents the largest weak selection from decreasing.
-- The Nothing branch discards six inputs. A maximum ranking can still
-- decrease because every output is smaller than the first input.
rankedPeel :: Bool -> Maybe Bool -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
rankedPeel anchor (Just False) (S a) (S b) (S c) (S d) (S e) (S f) (S g) =
  rankedAgain anchor (nextMode a) b c d e f g a
rankedPeel anchor (Just True) (S a) (S b) (S c) (S d) (S e) (S f) (S g) =
  rankedAgain anchor (nextMode a) b a c d e f g
rankedPeel anchor Nothing (S a) _ _ _ _ _ _ = rankedAgain anchor (nextMode a) a a a a a a a
rankedPeel anchor _ _ _ _ _ _ _ _ = if anchor then Z else S Z

rankedAgain :: Bool -> Maybe Bool -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
rankedAgain anchor mode a b c d e f g = rankedPeel anchor mode a b c d e f g

badPeel :: Bool -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
badPeel False (S a) (S b) (S c) (S d) (S e) (S f) (S g) =
  badPermute (growTag a) b c d e f g a
badPeel True  (S a) (S b) (S c) (S d) (S e) (S f) (S g) =
  badPermute (growTag a) b a c d e f g
-- The first Nat is greater than the last Nat. Every argument is
-- unchanged, so the strict off-diagonal edge does not give a descent.
badPeel tag (S Z) b c d e f Z = badPermute tag (S Z) b c d e f Z
badPeel _ _ _ _ _ _ _ _ = Z

badPermute :: Bool -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat -> Nat
badPermute tag a b c d e f g = badPeel tag a b c d e f g

-- An endpoint replaces the scrutinized expression, as in a cast checker.
castLike :: Nat -> Nat -> Nat
castLike (S _) endpoint = checkKind endpoint endpoint
castLike Z _ = Z

checkKind :: Nat -> Nat -> Nat
checkKind endpoint wanted = castLike endpoint wanted
