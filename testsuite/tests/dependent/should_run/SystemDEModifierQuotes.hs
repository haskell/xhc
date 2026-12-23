{-# LANGUAGE LinearTypes, NoModifiers, TemplateHaskell #-}
module SystemDEModifierQuotes (logical, programmatic, linear) where

import qualified GHC.TerminationMode as Mode
import Language.Haskell.TH (Q, Type)

type ProgrammaticAlias = Mode.P

logical, programmatic, linear :: Q Type
logical = [t| Bool %Mode.L -> Bool |]
programmatic = [t| Bool %ProgrammaticAlias -> Bool |]
linear = [t| Bool %1 -> Bool |]
