{-# OPTIONS_GHC -O2 #-} {-# OPTIONS_GHC -fwrite-source-equations #-}
module NativePromotedClassAltProv (Alternate(..)) where
class Alternate t where
    spare :: t a -> ()
    alternate :: (a -> b) -> t a -> t b
instance Alternate Maybe where
    spare _ = ()
    alternate _ _ = Nothing
