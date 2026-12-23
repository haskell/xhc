-- | Read the unfoldings of '$bQ' and 'mkT' from the interface of
-- 'NativeLinearConUnfoldingLib'.
module NativeLinearConUnfolding where

import NativeLinearConUnfoldingLib

viaBuilder :: T
viaBuilder = Q [True]

viaFunction :: T
viaFunction = mkT "text"
