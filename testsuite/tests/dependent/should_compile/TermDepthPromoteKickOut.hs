{-# LANGUAGE GADTs, TypeFamilies, DataKinds, ScopedTypeVariables #-}
module TermDepthPromoteKickOut where

import GHC.TypeLits (Symbol)

data GhcPs
data SrcSpan = MkSpan
data EpaLocation = MkLoc
data EpToken (tok :: Symbol) = EpTok EpaLocation
data NoExtField = NoExtField
data RdrName = MkRdr

data GenLocated l e = L l e
type LocatedN a = GenLocated Int a

class HasLoc a where
  getLoc :: a -> SrcSpan
instance HasLoc (GenLocated SrcSpan e) where
  getLoc (L s _) = s

class HasAnnotation a where
  noAnn :: a
instance HasAnnotation Bool where
  noAnn = True

reLocA :: (HasLoc (GenLocated a e), HasAnnotation b) => GenLocated a e -> GenLocated b e
reLocA (L _ e) = L noAnn e

type family IdP p
type instance IdP GhcPs = RdrName

type family Anno a
type instance Anno RdrName = Int
type instance Anno (IEWrappedName GhcPs) = Bool
type instance Anno (IE GhcPs) = Bool

type family XRec p a
type instance XRec GhcPs a = GenLocated (Anno a) a

type LIdP p = XRec p (IdP p)

type family XIEType p
type instance XIEType GhcPs = EpToken "type"

type family XIEName p
type instance XIEName GhcPs = NoExtField

data IEWrappedName p
  = IEName (XIEName p) (LIdP p)
  | IEType (XIEType p) (LIdP p)

data IE p = IEThingWith (XRec p (IEWrappedName p)) [XRec p (IEWrappedName p)]

type LIE p = XRec p (IE p)

class Dummy a where
  mkDummy :: IO a

instance Dummy (LocatedN RdrName) where
  mkDummy = pure (L 0 MkRdr)

f :: Bool -> SrcSpan -> EpaLocation -> LocatedN RdrName -> IO (LIE GhcPs)
f isParentOperator srcParent loc childRdr = do
  parentRdr <- mkDummy
  let parentLIE = reLocA $ L srcParent $ if isParentOperator
                    then IEType (EpTok loc) parentRdr
                    else IEName NoExtField parentRdr
      childLIE  = reLocA $ L srcParent $ IEName NoExtField childRdr
      x :: LIE GhcPs = reLocA $ L srcParent $ IEThingWith parentLIE [childLIE]
  return x
