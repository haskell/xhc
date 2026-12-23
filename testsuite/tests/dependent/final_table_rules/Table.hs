{-# LANGUAGE CPP, DependentTypes #-}
module Table where
import Function
-- Rule is below this module only through Action.
#if !defined(UNRELATED)
import Action (act)
#endif

-- The equations of g use the equations of f.
g :: Nat -> Nat
g Z     = f Z
g (S n) = S (g n)

-- A function that the last check of the tables reads.
same :: a -> a
same x = x

-- The check for an unused result looks through Result and loads Rule.
-- Nothing else in this module loads it.
#if defined(RUN)
run :: IO ()
run = do { act; pure () }
#endif
