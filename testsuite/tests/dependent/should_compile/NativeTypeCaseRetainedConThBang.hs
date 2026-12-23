{-# LANGUAGE DependentTypes, ListTuplePuns, TemplateHaskell #-}
module NativeTypeCaseRetainedConThBang where
import GHC.Types (Multiplicity(One))
import Language.Haskell.TH

$(do
  b <- newName "b"
  let parent = mkName "StrictBang"
      payload = GadtValueArg (Bang NoSourceUnpackedness SourceStrict) (PromotedT 'One) (ConT ''Int)
      binder = GadtIndexArg b (ConT ''Bool)
  pure [DataD [] parent [] Nothing [RetainedGadtC [parent] [binder, payload] (ConT parent)] []])
