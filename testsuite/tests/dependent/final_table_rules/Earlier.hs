module Earlier where
import Function (Nat)
import Rule (e)

-- A module that loads Rule. No other module imports it.
earlier :: Nat -> Nat
earlier = e
