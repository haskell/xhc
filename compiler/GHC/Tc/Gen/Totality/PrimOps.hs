-- | Allowlist and literal precondition checks for total primitive operations.
module GHC.Tc.Gen.Totality.PrimOps
  ( isTotalPrimOp
  , isSafeLiteralPrimOpApp
  ) where

import GHC.Prelude

import GHC.Builtin.PrimOps (PrimOp (..))
import GHC.Core (CoreExpr, Expr (..))
import GHC.Types.Literal (LitNumType (..), Literal (LitNumber))

{- Note [Total primitive operations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'isTotalPrimOp' is the explicit allowlist of primitive operations that are
always memory-safe, non-trapping, and terminating for every well-typed input.
'isSafeLiteralPrimOpApp' adds local rules for primitive operations that are
safe only when a literal argument satisfies a specific precondition:

  * Signed division and remainder (@quotInt#@, @remInt#@, @quotRemInt#@, and
    fixed-width signed forms): total when the divisor is a literal other than
    @0@ and @-1@. Division by @0@ traps, and signed @minBound / (-1)@ traps
    on overflow.
  * Unsigned single-word division and remainder (@quotWord#@, @remWord#@,
    @quotRemWord#@, and fixed-width unsigned forms): total when the divisor is
    a non-zero literal. @quotRemWord2#@ stays excluded because it traps unless
    the high word is smaller than the divisor.
  * Unchecked shifts (@uncheckedShiftL#@, @uncheckedIShiftRA#@, and siblings):
    total only when the shift count is a literal in @[0 .. width - 1]@ for the
    operand bit width (using the target platform word size for @Int#@ and
    @Word#@). Out-of-range shifts have undefined behaviour and produce poison
    on the LLVM backend, so variable or out-of-range shifts stay excluded.
  * @chr#@: total only when the argument is a literal in @[0 .. 0x10FFFF]@,
    matching the valid Unicode scalar range of 'Char#'. Arbitrary @Int#@
    arguments stay excluded.

Operations that remain excluded from 'isTotalPrimOp':
  * Operations that dereference or fabricate addresses (@addrToAny#@,
    @anyToAddr#@, @remAddr#@, @int2Addr#@) or forge tags (@tagToEnum#@, except
    the @Bool@ comparison rule in 'walkHead').
  * Mutable-reference and STM operations (@newMutVar#@, @readMutVar#@,
    @writeMutVar#@, @newTVar#@, @readTVar#@, @writeTVar#@): higher-order
    mutable cells encode Landin's knot (non-termination without syntactic
    recursion or non-positive datatypes), and @readTVar#@/@writeTVar#@ abort
    in the RTS if called outside @atomically#@.
-}

-- | Explicit allowlist of pure, memory-safe, non-trapping primitive operations.
-- See Note [Total primitive operations].
isTotalPrimOp :: PrimOp -> Bool
isTotalPrimOp op = case op of
  -- Char comparisons and ord#
  CharGtOp -> True; CharGeOp -> True; CharEqOp -> True; CharNeOp -> True
  CharLtOp -> True; CharLeOp -> True; OrdOp -> True
  -- Int8#
  Int8ToIntOp -> True; IntToInt8Op -> True; Int8NegOp -> True
  Int8AddOp -> True; Int8SubOp -> True; Int8MulOp -> True; Int8ToWord8Op -> True
  Int8EqOp -> True; Int8GeOp -> True; Int8GtOp -> True
  Int8LeOp -> True; Int8LtOp -> True; Int8NeOp -> True
  -- Word8#
  Word8ToWordOp -> True; WordToWord8Op -> True
  Word8AddOp -> True; Word8SubOp -> True; Word8MulOp -> True
  Word8AndOp -> True; Word8OrOp -> True; Word8XorOp -> True; Word8NotOp -> True
  Word8ToInt8Op -> True
  Word8EqOp -> True; Word8GeOp -> True; Word8GtOp -> True
  Word8LeOp -> True; Word8LtOp -> True; Word8NeOp -> True
  -- Int16#
  Int16ToIntOp -> True; IntToInt16Op -> True; Int16NegOp -> True
  Int16AddOp -> True; Int16SubOp -> True; Int16MulOp -> True; Int16ToWord16Op -> True
  Int16EqOp -> True; Int16GeOp -> True; Int16GtOp -> True
  Int16LeOp -> True; Int16LtOp -> True; Int16NeOp -> True
  -- Word16#
  Word16ToWordOp -> True; WordToWord16Op -> True
  Word16AddOp -> True; Word16SubOp -> True; Word16MulOp -> True
  Word16AndOp -> True; Word16OrOp -> True; Word16XorOp -> True; Word16NotOp -> True
  Word16ToInt16Op -> True
  Word16EqOp -> True; Word16GeOp -> True; Word16GtOp -> True
  Word16LeOp -> True; Word16LtOp -> True; Word16NeOp -> True
  -- Int32#
  Int32ToIntOp -> True; IntToInt32Op -> True; Int32NegOp -> True
  Int32AddOp -> True; Int32SubOp -> True; Int32MulOp -> True; Int32ToWord32Op -> True
  Int32EqOp -> True; Int32GeOp -> True; Int32GtOp -> True
  Int32LeOp -> True; Int32LtOp -> True; Int32NeOp -> True
  -- Word32#
  Word32ToWordOp -> True; WordToWord32Op -> True
  Word32AddOp -> True; Word32SubOp -> True; Word32MulOp -> True
  Word32AndOp -> True; Word32OrOp -> True; Word32XorOp -> True; Word32NotOp -> True
  Word32ToInt32Op -> True
  Word32EqOp -> True; Word32GeOp -> True; Word32GtOp -> True
  Word32LeOp -> True; Word32LtOp -> True; Word32NeOp -> True
  -- Int64#
  Int64ToIntOp -> True; IntToInt64Op -> True; Int64NegOp -> True
  Int64AddOp -> True; Int64SubOp -> True; Int64MulOp -> True; Int64ToWord64Op -> True
  Int64EqOp -> True; Int64GeOp -> True; Int64GtOp -> True
  Int64LeOp -> True; Int64LtOp -> True; Int64NeOp -> True
  -- Word64#
  Word64ToWordOp -> True; WordToWord64Op -> True
  Word64AddOp -> True; Word64SubOp -> True; Word64MulOp -> True
  Word64AndOp -> True; Word64OrOp -> True; Word64XorOp -> True; Word64NotOp -> True
  Word64ToInt64Op -> True
  Word64EqOp -> True; Word64GeOp -> True; Word64GtOp -> True
  Word64LeOp -> True; Word64LtOp -> True; Word64NeOp -> True
  -- Int#
  IntAddOp -> True; IntSubOp -> True; IntMulOp -> True
  IntMul2Op -> True; IntMulMayOfloOp -> True
  IntAndOp -> True; IntOrOp -> True; IntXorOp -> True; IntNotOp -> True
  IntNegOp -> True; IntAddCOp -> True; IntSubCOp -> True
  IntGtOp -> True; IntGeOp -> True; IntEqOp -> True; IntNeOp -> True
  IntLtOp -> True; IntLeOp -> True
  IntToWordOp -> True; IntToFloatOp -> True; IntToDoubleOp -> True
  -- Word#
  WordAddOp -> True; WordAddCOp -> True; WordSubCOp -> True; WordAdd2Op -> True
  WordSubOp -> True; WordMulOp -> True; WordMul2Op -> True
  WordAndOp -> True; WordOrOp -> True; WordXorOp -> True; WordNotOp -> True
  WordToIntOp -> True; WordToFloatOp -> True; WordToDoubleOp -> True
  WordGtOp -> True; WordGeOp -> True; WordEqOp -> True; WordNeOp -> True
  WordLtOp -> True; WordLeOp -> True
  PopCnt8Op -> True; PopCnt16Op -> True; PopCnt32Op -> True; PopCnt64Op -> True; PopCntOp -> True
  Clz8Op -> True; Clz16Op -> True; Clz32Op -> True; Clz64Op -> True; ClzOp -> True
  Ctz8Op -> True; Ctz16Op -> True; Ctz32Op -> True; Ctz64Op -> True; CtzOp -> True
  BSwap16Op -> True; BSwap32Op -> True; BSwap64Op -> True; BSwapOp -> True
  BRev8Op -> True; BRev16Op -> True; BRev32Op -> True; BRev64Op -> True; BRevOp -> True
  Narrow8IntOp -> True; Narrow16IntOp -> True; Narrow32IntOp -> True
  Narrow8WordOp -> True; Narrow16WordOp -> True; Narrow32WordOp -> True
  -- Float# and Double# (IEEE-754 operations do not trap)
  FloatGtOp -> True; FloatGeOp -> True; FloatEqOp -> True; FloatNeOp -> True
  FloatLtOp -> True; FloatLeOp -> True; FloatMinOp -> True; FloatMaxOp -> True
  FloatAddOp -> True; FloatSubOp -> True; FloatMulOp -> True; FloatDivOp -> True
  FloatNegOp -> True; FloatFabsOp -> True; FloatToDoubleOp -> True
  DoubleGtOp -> True; DoubleGeOp -> True; DoubleEqOp -> True; DoubleNeOp -> True
  DoubleLtOp -> True; DoubleLeOp -> True; DoubleMinOp -> True; DoubleMaxOp -> True
  DoubleAddOp -> True; DoubleSubOp -> True; DoubleMulOp -> True; DoubleDivOp -> True
  DoubleNegOp -> True; DoubleFabsOp -> True; DoubleToFloatOp -> True
  CastDoubleToWord64Op -> True; CastWord64ToDoubleOp -> True
  -- Tag inspection (never tagToEnum#)
  DataToTagSmallOp -> True; DataToTagLargeOp -> True
  -- Array length header reads (no indexing, cannot fail or diverge)
  SizeofArrayOp -> True; SizeofMutableArrayOp -> True
  SizeofSmallArrayOp -> True; SizeofSmallMutableArrayOp -> True
  GetSizeofSmallMutableArrayOp -> True
  SizeofByteArrayOp -> True; SizeofMutableByteArrayOp -> True
  GetSizeofMutableByteArrayOp -> True
  _ -> False

-- | Check whether a conditionally safe primitive operation is applied to a
-- literal argument that satisfies its safety precondition.
-- See Note [Total primitive operations].
isSafeLiteralPrimOpApp :: Int -> PrimOp -> [CoreExpr] -> Bool
isSafeLiteralPrimOpApp word_bits op val_args = case (op, val_args) of
  (ChrOp, [arg])
    | Just c <- litNumArg LitNumInt arg -> c >= 0 && c <= 0x10FFFF
  (_, [_, divisor])
    | Just (nt, is_signed) <- safeDivisorPrimOp op
    , Just d <- litNumArg nt divisor ->
        d /= 0 && (not is_signed || d /= (-1))
  (_, [_, shift_amt])
    | Just width <- safeShiftWidth word_bits op
    , Just n <- litNumArg LitNumInt shift_amt ->
        n >= 0 && n < fromIntegral width
  _ -> False
  where
    stripTicks (Tick _ inner) = stripTicks inner
    stripTicks other          = other

    litNumArg expected e = case stripTicks e of
      Lit (LitNumber nt n) | nt == expected -> Just n
      _                                     -> Nothing

    safeDivisorPrimOp p = case p of
      IntQuotOp       -> Just (LitNumInt, True)
      IntRemOp        -> Just (LitNumInt, True)
      IntQuotRemOp    -> Just (LitNumInt, True)
      Int8QuotOp      -> Just (LitNumInt8, True)
      Int8RemOp       -> Just (LitNumInt8, True)
      Int8QuotRemOp   -> Just (LitNumInt8, True)
      Int16QuotOp     -> Just (LitNumInt16, True)
      Int16RemOp      -> Just (LitNumInt16, True)
      Int16QuotRemOp  -> Just (LitNumInt16, True)
      Int32QuotOp     -> Just (LitNumInt32, True)
      Int32RemOp      -> Just (LitNumInt32, True)
      Int32QuotRemOp  -> Just (LitNumInt32, True)
      Int64QuotOp     -> Just (LitNumInt64, True)
      Int64RemOp      -> Just (LitNumInt64, True)
      WordQuotOp      -> Just (LitNumWord, False)
      WordRemOp       -> Just (LitNumWord, False)
      WordQuotRemOp   -> Just (LitNumWord, False)
      Word8QuotOp     -> Just (LitNumWord8, False)
      Word8RemOp      -> Just (LitNumWord8, False)
      Word8QuotRemOp  -> Just (LitNumWord8, False)
      Word16QuotOp    -> Just (LitNumWord16, False)
      Word16RemOp     -> Just (LitNumWord16, False)
      Word16QuotRemOp -> Just (LitNumWord16, False)
      Word32QuotOp    -> Just (LitNumWord32, False)
      Word32RemOp     -> Just (LitNumWord32, False)
      Word32QuotRemOp -> Just (LitNumWord32, False)
      Word64QuotOp    -> Just (LitNumWord64, False)
      Word64RemOp     -> Just (LitNumWord64, False)
      _               -> Nothing

    safeShiftWidth wb p = case p of
      Int8SllOp   -> Just 8;  Int8SraOp   -> Just 8;  Int8SrlOp   -> Just 8
      Word8SllOp  -> Just 8;  Word8SrlOp  -> Just 8
      Int16SllOp  -> Just 16; Int16SraOp  -> Just 16; Int16SrlOp  -> Just 16
      Word16SllOp -> Just 16; Word16SrlOp -> Just 16
      Int32SllOp  -> Just 32; Int32SraOp  -> Just 32; Int32SrlOp  -> Just 32
      Word32SllOp -> Just 32; Word32SrlOp -> Just 32
      Int64SllOp  -> Just 64; Int64SraOp  -> Just 64; Int64SrlOp  -> Just 64
      Word64SllOp -> Just 64; Word64SrlOp -> Just 64
      IntSllOp    -> Just wb; IntSraOp    -> Just wb; IntSrlOp    -> Just wb
      WordSllOp   -> Just wb; WordSrlOp   -> Just wb
      _           -> Nothing
