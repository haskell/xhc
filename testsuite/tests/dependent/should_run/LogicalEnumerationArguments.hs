{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_)
import GHC.TerminationMode (L)
import qualified LogicalEnumerationProvider as Paint

passColour :: Paint.Colour %L -> Bool
passColour colour = Paint.isRed (colour)

passOrder :: Ordering %L -> Bool
passOrder ordering = Paint.isLess ordering

ordinary :: Paint.Colour -> Bool
ordinary Paint.Red = True
ordinary _ = False

conditional :: Bool %L -> Bool
conditional b = Paint.isRed (if b then Paint.Red else Paint.Green)

forwardList :: [Bool] %L -> Bool
forwardList xs = Paint.listFlag xs

listFromFlag :: Bool %L -> Bool
listFromFlag b = forwardList ([b, False])

{-# NOINLINE closedListFlag #-}
closedListFlag :: Bool
closedListFlag = Paint.listFlag [False, True]

ordinaryList :: Bool -> Bool
ordinaryList b = foldr (&&) True [b, error "ordinary list element"]

fromMaybeCase :: Maybe Bool %L -> Bool
fromMaybeCase flag = Paint.acceptsBool (case flag of Nothing -> False; Just b -> b)

fromListCase :: [Bool] %L -> Bool
fromListCase xs = Paint.acceptsBool (case xs of [] -> False; b : _ -> b)

computedOperand :: Bool
computedOperand = Paint.acceptsBool (Paint.isRed Paint.Red)

programmaticListCase :: [Bool] -> Bool
programmaticListCase xs = Paint.acceptsBool (case xs of [] -> False; x : _ -> x)

singleMaybeCase :: Maybe Bool %L -> Bool
singleMaybeCase x = Paint.acceptsBool (case x of Just b -> b)

programmaticCaseArm :: Bool -> Maybe Bool %L -> Bool
programmaticCaseArm p x = Paint.acceptsBool (case x of Nothing -> p; Just b -> b)

tailCase :: [Bool] %L -> Bool
tailCase xs = Paint.listFlag (case xs of [] -> []; _ : rest -> rest)

main :: IO ()
main = do
  print
    ( [Paint.isRed (Paint.Red), passColour Paint.Green, Paint.isRed Paint.Blue]
    , [passOrder LT, Paint.isLess EQ, passOrder GT]
    , map ordinary [Paint.Red, Paint.Green, Paint.Blue]
    , (Paint.paint True, Paint.roundTrip Paint.Blue, Paint.fromOrdinary Paint.Green, Paint.forward Paint.Red)
    , [Paint.acceptsPacket (Paint.Packet (Paint.Flags True False) False), Paint.fromBit True]
    , [conditional True, conditional False]
    )
  case Paint.makeNat True of
    Paint.Succ Paint.Zero -> putStrLn "nat result"
    _ -> error "unexpected Nat result"
  print [Paint.maybeFlag (Just True), Paint.maybeFlag Nothing,
         Paint.listFlag [], forwardList ((:) True []), listFromFlag True,
         closedListFlag, Paint.nestedListFlag [[True], [False]]]
  print (ordinaryList False)
  print (fromMaybeCase (Just True), fromMaybeCase Nothing, fromListCase ((:) True []),
         fromListCase [], tailCase ((:) False ((:) True [])))
  print (computedOperand, programmaticListCase [True], singleMaybeCase (Just True),
         programmaticCaseArm True Nothing)
  forM_ [Paint.partialPacket True, Paint.partialFromMaybe (Just True)] $ \packet -> do
    case packet of
      Paint.Packet (Paint.Flags first _) lastField -> print (first, lastField)
    let field = case packet of Paint.Packet (Paint.Flags _ second) _ -> second
    forced <- try (evaluate field) :: IO (Either ErrorCall Bool)
    case forced of
      Left err | takeWhile (/= '\n') (displayException err) == "partial packet field" ->
        putStrLn "forced partial packet field"
      _ -> error "expected the packet field to fail when forced"
  case Paint.partialOptional False of
    Nothing -> error "expected Just"
    Just lazyField -> do
      failed <- try (evaluate lazyField) :: IO (Either ErrorCall Bool)
      case failed of
        Left err | takeWhile (/= '\n') (displayException err) == "partial optional field" ->
          print (Paint.partialOptional True, "forced optional field")
        _ -> error "expected the optional field to fail when forced"
