{-# LANGUAGE NoDependentTypes #-} {-# OPTIONS_GHC -fwrite-source-equations #-}
module NativeRetainedPackageProjRule () where
import PackedLength (packageLength)
import PackedVecLibrary (Nat(..))
{-# RULES "packageLength/zero" forall p. packageLength p = Z #-}
