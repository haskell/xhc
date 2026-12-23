{-# LANGUAGE DependentTypes, ListTuplePuns #-}
module Main where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import NativeOpenCharReadbackProvider (literalChar (..), literalLeft (..), literalRight (..))

characterProof :: forall (b :: Bool). Proxy b -> literalChar b :~: 'λ'
characterProof _ = Refl

leftProof :: forall (b :: Bool). Proxy b -> literalLeft b :~: '( 'λ', b)
leftProof _ = Refl

rightProof :: forall (b :: Bool). Proxy b -> literalRight b :~: '(b, 'λ')
rightProof _ = Refl

main :: IO ()
main = case (characterProof @True Proxy, leftProof @True Proxy, rightProof @False Proxy) of
  (Refl, Refl, Refl) ->
    print (literalChar True == 'λ' && literalLeft True == ('λ', True)
                                  && literalRight False == (False, 'λ'))
