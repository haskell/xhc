{-# LANGUAGE DependentTypes, DataKinds, LambdaCase, TemplateHaskell #-}
-- Verify that reify on a data constructor preserves ForEachT in DataConI,
-- including for vacuous retained fields that collapse to arrows in the wrapper
-- type, while leaving ordinary non-dependent constructors unchanged.
module ReifyDataConForEach where

import qualified Data.Kind as K
import Language.Haskell.TH

data Nat = Z | S Nat

data Vec a (n :: Nat) where
  VNil  :: Vec a 'Z
  VCons :: a -> Vec a n -> Vec a ('S n)

-- Vacuous visible foreach with strict field.
data VacStrict where
  MkVacStrict :: foreach (n :: Nat) -> !Int -> VacStrict

-- Non-vacuous and vacuous foreach fields together.
data VacMixed a where
  MkVacMixed :: foreach (n :: Nat) (m :: Nat) -> Vec a n -> VacMixed a

-- Vacuous foreach before an interior forall.
data VacLateForall where
  MkVacLateForall :: foreach (n :: Nat) -> forall a. a -> VacLateForall

-- Vacuous foreach after a class constraint.
data VacCtx a where
  MkVacCtx :: Eq a => foreach (n :: Nat) -> a -> VacCtx a

-- Vacuous foreach with an unpacked strict field.
data VacUnpack where
  MkVacUnpack :: foreach (n :: Nat) -> {-# UNPACK #-} !Int -> VacUnpack

-- Ordinary dependent constructor (non-vacuous).
data DepBox where
  MkDepBox :: foreach (n :: Nat) -> Vec Int n -> DepBox

-- Invisible foreach constructor.
data InvBox where
  MkInvBox :: foreach (n :: Nat). Vec Int n -> InvBox

-- Ordinary non-dependent constructor (control).
data PlainCon = MkPlainCon Int Bool

$(do
  let expectCon :: Name -> (Type -> Bool) -> Q ()
      expectCon nm check = do
        info <- reify nm
        case info of
          DataConI _ ty _
            | check ty -> pure ()
            | otherwise -> fail ("Unexpected DataConI type for " ++ show nm ++ ": " ++ show ty)
          other -> fail ("Expected DataConI for " ++ show nm ++ ", got: " ++ show other)

      isArrowOf f g (AppT (AppT ArrowT a) b)             = f a && g b
      isArrowOf f g (AppT (AppT (AppT MulArrowT _) a) b) = f a && g b
      isArrowOf _ _ _                                    = False

      isCon nm (ConT c) = c == nm
      isCon _ _         = False

      isNat = isCon ''Nat

  expectCon 'MkVacStrict $ \case
    ForEachT Nothing _ _ dom rest ->
      isNat dom && isArrowOf (isCon ''Int) (isCon ''VacStrict) rest
    _ -> False

  expectCon 'MkVacMixed $ \case
    ForallT [_] []
      (ForEachT Nothing n _ d1
        (ForEachT Nothing _ _ d2 rest)) ->
      isNat d1 && isNat d2 && isArrowOf
        (\case { AppT (AppT (ConT v) (VarT _)) (IndexVarT nUse) -> v == ''Vec && n == nUse; _ -> False })
        (\case { AppT (ConT r) (VarT _) -> r == ''VacMixed; _ -> False })
        rest
    _ -> False

  expectCon 'MkVacLateForall $ \case
    ForEachT Nothing _ _ dom (ForallT [_] [] rest) ->
      isNat dom && isArrowOf (\case { VarT _ -> True; _ -> False }) (isCon ''VacLateForall) rest
    _ -> False

  expectCon 'MkVacCtx $ \case
    ForallT [_] [AppT (ConT eq) (VarT _)]
      (ForEachT Nothing _ _ dom rest) ->
      eq == ''Eq && isNat dom && isArrowOf
        (\case { VarT _ -> True; _ -> False })
        (\case { AppT (ConT r) (VarT _) -> r == ''VacCtx; _ -> False })
        rest
    _ -> False

  expectCon 'MkVacUnpack $ \case
    ForEachT Nothing _ _ dom rest ->
      isNat dom && isArrowOf (isCon ''Int) (isCon ''VacUnpack) rest
    _ -> False

  expectCon 'MkDepBox $ \case
    ForEachT Nothing n _ dom rest ->
      isNat dom && isArrowOf
        (\case { AppT (AppT (ConT v) (ConT i)) (IndexVarT nUse) -> v == ''Vec && i == ''Int && n == nUse; _ -> False })
        (isCon ''DepBox)
        rest
    _ -> False

  expectCon 'MkInvBox $ \case
    ForEachT (Just SpecifiedSpec) n _ dom rest ->
      isNat dom && isArrowOf
        (\case { AppT (AppT (ConT v) (ConT i)) (IndexVarT nUse) -> v == ''Vec && i == ''Int && n == nUse; _ -> False })
        (isCon ''InvBox)
        rest
    _ -> False

  expectCon 'MkPlainCon $
    isArrowOf (isCon ''Int) (isArrowOf (isCon ''Bool) (isCon ''PlainCon))

  -- Also verify that reified ForEachT from DataConI splices back cleanly.
  DataConI _ depTy _ <- reify 'MkDepBox
  DataConI _ vacTy _ <- reify 'MkVacStrict
  pure
    [ SigD (mkName "splicedDepBox") depTy
    , ValD (VarP (mkName "splicedDepBox")) (NormalB (ConE 'MkDepBox)) []
    , SigD (mkName "splicedVacStrict") vacTy
    , ValD (VarP (mkName "splicedVacStrict")) (NormalB (ConE 'MkVacStrict)) []
    ])

checkKind :: K.Type -> K.Type
checkKind a = a
