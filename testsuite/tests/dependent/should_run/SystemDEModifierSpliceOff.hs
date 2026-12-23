{-# LANGUAGE CPP, LinearTypes, Modifiers, NoDependentTypes, TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-unrecognised-modifiers #-}
module SystemDEModifierSpliceOff where

import SystemDEModifierQuotes

#ifdef LINEAR
type Example = $(linear)
#elif defined(PROGRAMMATIC)
type Example = $(programmatic)
#else
type Example = $(logical)
#endif
