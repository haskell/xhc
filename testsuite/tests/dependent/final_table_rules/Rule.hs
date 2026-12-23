{-# LANGUAGE CPP #-}
module Rule (Hidden(..), e) where
import Function

newtype Hidden = Hidden ()

e :: Nat -> Nat
e n = n
{-# NOINLINE e #-}

-- The rule is not an orphan, so GHC sees it only after it loads this module.
#if defined(RULE)
{-# RULES "e/f" forall n. f (e n) = Z #-}
#endif
