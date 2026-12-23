{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}

module Main where

import Language.Haskell.TH
import PatSynVisForAllThLib

buildWithTypeE :: T Int
buildWithTypeE =
  $(pure (AppE (AppE (ConE 'P) (TypeE (ConT ''Int))) (LitE (IntegerL 9))))

matchWithTypeP :: T Int -> Int
matchWithTypeP =
  $(do x <- newName "x"
       pure (LamE [ConP 'P [] [TypeP (ConT ''Int), VarP x]] (VarE x)))

-- T1-22 Bug A & Bug B: quote-splice round-trip of mixed universal and
-- visible-universal + visible-existential (empty required context) signatures.
$( [d|
    pattern QSpliced :: forall a. forall b -> (a, b) -> U a b
    pattern QSpliced b p = MkU b p

    pattern BothNoReqSpliced :: forall a -> () => forall b -> Show b => a -> b -> Pair a
    pattern BothNoReqSpliced a b x y = MkPair a b x y

    pattern LateSpliced :: Int -> forall a -> a -> Late a
    pattern LateSpliced n a x = MkLate a n x

    pattern LateCtxSpliced :: Int -> forall a -> Show a => a -> LateCtx a
    pattern LateCtxSpliced n a x = MkLateCtx a n x

    pattern LateExCtxSpliced :: Int -> forall a -> Show a => a -> LateShowBox
    pattern LateExCtxSpliced n a x = MkLateShowBox a n x

    pattern HigherSpliced :: (forall a -> a -> a) -> (forall a -> a -> a)
    pattern HigherSpliced f = f
  |] )

-- Also splice a pattern synonym signature directly from reify output.
$(do PatSynI _ qTy <- reify 'QLib
     PatSynI _ bTy <- reify 'BothNoReqLib
     PatSynI _ lateTy <- reify 'LateLib
     PatSynI _ lateCtxTy <- reify 'LateCtxLib
     PatSynI _ lateExCtxTy <- reify 'LateExCtxLib
     PatSynI _ higherTy <- reify 'HigherLib
     let qName = mkName "QReified"
         bName = mkName "BothNoReqReified"
         lateName = mkName "LateReified"
         lateCtxName = mkName "LateCtxReified"
         lateExCtxName = mkName "LateExCtxReified"
         higherName = mkName "HigherReified"
         a = mkName "a"
         b = mkName "b"
         n = mkName "n"
         p = mkName "p"
         x = mkName "x"
         y = mkName "y"
     pure
       [ PatSynSigD qName qTy
       , PatSynD qName (PrefixPatSyn [b, p]) ImplBidir (ConP 'MkU [] [VarP b, VarP p])
       , PatSynSigD bName bTy
       , PatSynD bName (PrefixPatSyn [a, b, x, y]) ImplBidir (ConP 'MkPair [] [VarP a, VarP b, VarP x, VarP y])
       , PatSynSigD lateName lateTy
       , PatSynD lateName (PrefixPatSyn [n, a, x]) ImplBidir (ConP 'MkLate [] [VarP a, VarP n, VarP x])
       , PatSynSigD lateCtxName lateCtxTy
       , PatSynD lateCtxName (PrefixPatSyn [n, a, x]) ImplBidir (ConP 'MkLateCtx [] [VarP a, VarP n, VarP x])
       , PatSynSigD lateExCtxName lateExCtxTy
       , PatSynD lateExCtxName (PrefixPatSyn [n, a, x]) ImplBidir (ConP 'MkLateShowBox [] [VarP a, VarP n, VarP x])
       , PatSynSigD higherName higherTy
       , PatSynD higherName (PrefixPatSyn [x]) ImplBidir (VarP x)
       ])

useQ :: U Int Bool -> Int
useQ (QSpliced Bool (n, _)) = n

useQReified :: U Int Bool -> Int
useQReified (QReified Bool (n, _)) = n

useBoth :: Pair Int -> String
useBoth (BothNoReqSpliced Int _ n y) = show n ++ ":" ++ show y

useBothReified :: Pair Int -> String
useBothReified (BothNoReqReified Int _ n y) = show n ++ ":" ++ show y

useLate :: Late Bool -> (Int, Bool)
useLate (LateReified n Bool x) = (n, x)

useLateCtx :: LateCtx a -> (Int, String)
useLateCtx (LateCtxReified n _ x) = (n, show x)

useLateExCtx :: LateShowBox -> (Int, String)
useLateExCtx (LateExCtxReified n _ x) = (n, show x)

useHigher :: (forall a -> a -> a) -> Bool
useHigher (HigherReified f) = f Bool True

main :: IO ()
main = do
  print $(checkReify 'P)
  print $(checkReify 'Ex)
  print $(checkReify 'QSpliced)
  print $(checkReify 'BothNoReqSpliced)
  print (matchWithTypeP buildWithTypeE)
  print (useQ (QSpliced Bool (7, True)))
  print (useQReified (QReified Bool (8, False)))
  putStrLn (useBoth (BothNoReqSpliced Int Bool 3 True))
  putStrLn (useBothReified (BothNoReqReified Int Char 4 'z'))
  print (useLate (LateSpliced 12 Bool True))
  print (useLateCtx (LateCtxSpliced 13 Bool False))
  print (useLateExCtx (LateExCtxSpliced 14 Char 'x'))
  print (useHigher (HigherSpliced (\_ x -> x)))
