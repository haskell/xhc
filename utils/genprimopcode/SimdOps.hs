-- | Operations with different input and output types.
module SimdOps (primops, primopConstructors, machOps) where

import Data.Char (toLower)
import Data.List (intercalate)
import Syntax

{- Note [Mixed SIMD signatures]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A vector spec in primops.txt.pp replaces every occurrence of VECTOR with
one type. For example, a dot product of bytes has two input element types
and an accumulator of a third type. Keep one table for the signatures in
GHC.Prim, the operand widths in Cmm and the required CPU features.

Append these entries after the primops in primops.txt.pp. Each entry has
its own tag. The generated PrimOp constructors share the operation code
with Cmm. A bitcast only changes the type and needs no instruction.

The last Int# of an immediate operation selects an instruction variant.
STG lowering checks the literal and stores it in the MachOp, so it does
not appear in the Cmm argument list.
-}

-- | The supported vector element types.
data Lane = I8 | U8 | I16 | U16 | I32 | U32 | I64 | U64 | F32 | F64
  deriving (Eq, Enum, Bounded, Show)

-- | Full, half and quarter vectors have 512, 256 and 128 bits.
data Shape = V Lane | Half Lane | Quarter Lane | Scalar Lane | Mask | Count

-- | F is the base requirement. The other features are additional.
data Feature = F | BW | CD | DQ | VBMI | VNNI | IFMA | BITALG | VPOPCNTDQ
             | BF16 | GFNI | VPCLMULQDQ
  deriving (Eq, Show)

-- | The public operation, its operand types and any immediate.
data Op = Op String Feature [Shape] Shape (Maybe [Int])

-- | The size of one lane in bits.
width :: Lane -> Int
width t = case t of
  I8  -> 8
  U8  -> 8
  I16 -> 16
  U16 -> 16
  I32 -> 32
  U32 -> 32
  I64 -> 64
  U64 -> 64
  F32 -> 32
  F64 -> 64

-- | The corresponding scalar name without its suffix.
scalar :: Lane -> String
scalar F32 = "Float"
scalar F64 = "Double"
scalar t = (if signed then "Int" else "Word") ++ show (width t)
  where signed = t `elem` [I8,I16,I32,I64]

-- | The Haskell type without its final hash.
hsType :: Shape -> String
hsType (V t)       = vectorName 512 t
hsType (Half t)    = vectorName 256 t
hsType (Quarter t) = vectorName 128 t
hsType (Scalar t)  = scalar t
hsType Mask        = "Word"
hsType Count       = "Int"

-- | Name the vector using its lane count.
vectorName :: Int -> Lane -> String
vectorName bits t = scalar t ++ "X" ++ show (bits `div` width t)

-- | The Cmm type of a register operand on x86-64.
cmmType :: Shape -> String
cmmType (V t)       = vector 512 t
cmmType (Half t)    = vector 256 t
cmmType (Quarter t) = vector 128 t
cmmType (Scalar t)  = element t
cmmType Mask        = "b64"
cmmType Count       = "b64"

-- | The Cmm vector type uses the element count.
vector :: Int -> Lane -> String
vector bits t = "cmmVec " ++ show (bits `div` width t) ++ " " ++ element t

-- | Cmm tracks floating-point lanes but not integer signedness.
element :: Lane -> String
element F32 = "f32"
element F64 = "f64"
element t   = "b" ++ show (width t)

-- | Each row lists operands in source order. The accumulator, index
-- vector or mask comes first where applicable.
operations :: [Op]
operations = concat
  [ concat
    [ [ op ("VPSLL" ++ s) feat [V u, Count] (V u)
      , op ("VPSRL" ++ s) feat [V u, Count] (V u)
      , op ("VPSRA" ++ s) feat [V i, Count] (V i)
      , op ("VPSRAV" ++ s) feat [V i, V u] (V i) ]
      ++ [ op (instr ++ s) feat [V u, V u] (V u)
         | u /= U32, instr <- ["VPSLLV", "VPSRLV"] ]
    | (s, i, u, feat) <- drop 1 ints ]
  , [ unary "VPOPCNTB" BITALG U8, unary "VPOPCNTW" BITALG U16
    , unary "VPOPCNTD" VPOPCNTDQ U32
    , unary "VPLZCNTD" CD U32, unary "VPLZCNTQ" CD U64
    , binary "VPANDND" F U32, binary "VPANDNQ" F U64
    , op "VPDPBUSD"  VNNI [V I32, V U8, V I8] (V I32)
    , op "VPDPBUSDS" VNNI [V I32, V U8, V I8] (V I32)
    , op "VPDPWSSD"  VNNI [V I32, V I16, V I16] (V I32)
    , op "VPDPWSSDS" VNNI [V I32, V I16, V I16] (V I32)
    , op "VPMADDWD" BW [V I16, V I16] (V I32)
    , op "VPMADDUBSW" BW [V U8, V I8] (V I16) ]
  , [ binary (instr ++ s) BW t
    | (s,i,u,_) <- take 2 ints
    , (instr,t) <- [("VPADDS",i),("VPSUBS",i),("VPADDUS",u),("VPSUBUS",u)] ]
  , [ binary "VPMULHUW" BW U16, binary "VPMULHW" BW I16
    , op "VPMULUDQ" F [V U32, V U32] (V U64)
    , op "VPMULDQ" F [V I32, V I32] (V I64)
    , ternary "VPMADD52LUQ" IFMA U64, ternary "VPMADD52HUQ" IFMA U64 ]
  , concat
    [ [ op ("VPERM" ++ s) feat [V u, V t] (V t)
      , op ("VPERMI2" ++ s) feat [V u, V t, V t] (V t) ]
    | (s, t, u, feat) <- [("B",U8,U8,VBMI), ("W",U16,U16,BW)
                          ,("D",U32,U32,F), ("Q",U64,U64,F)]
                          ++ [(s,t,u,F) | (s,t,u) <- floats] ]
  , [ op ("VPMOV" ++ sign ++ suffix) feat [src] (V dst)
    | (sign,b,w,d,q) <- [("SX",I8,I16,I32,I64), ("ZX",U8,U16,U32,U64)]
    , (suffix,feat,src,dst) <- [("BW",BW,Half b,w), ("BD",F,Quarter b,d)
                              ,("WD",F,Half w,d), ("DQ",F,Half d,q)] ]
  , [ op ("VPMOV" ++ sat ++ suffix) F [V d] dst
    | (sat,b,w,d) <- [("",U8,U16,U32), ("S",I8,I16,I32), ("US",U8,U16,U32)]
    , (suffix,dst) <- [("DB",Quarter b), ("DW",Half w)] ]
  , [ op "VPMOVQD" F [V U64] (Half U32) ]
  , [ op (instr ++ s) F [Mask, V t] (V t)
    | (prefix,s,t) <- [("VP","D",U32), ("VP","Q",U64), ("V","PS",F32), ("V","PD",F64)]
    , instr <- [prefix ++ "COMPRESS", prefix ++ "EXPAND"] ]
  , concat
    [ [ op ("VPCMPEQ" ++ s) feat [V i, V i] Mask
      , op ("VPCMPGT" ++ s) feat [V i, V i] Mask
      , imm ("VPCMP" ++ s) feat [V i, V i] Mask [0..7]
      , imm ("VPCMPU" ++ s) feat [V u, V u] Mask [0..7]
      , op ("VPBLENDM" ++ s) feat [Mask, V u, V u] (V u)
      , op ("VPMOV" ++ s ++ "2M") (if feat == BW then BW else DQ) [V u] Mask ]
    | (s,i,u,feat) <- ints ]
  , [ imm "VGF2P8AFFINEQB" GFNI [V U8, V U8] (V U8) [0..255]
    , imm "VPCLMULQDQ" VPCLMULQDQ [V U64, V U64] (V U64) [0,1,16,17] ]
  , concat
    [ [ unary ("VRCP14" ++ s) F t, unary ("VRSQRT14" ++ s) F t
      , unary ("VGETEXP" ++ s) F t
      , imm ("VGETMANT" ++ s) F [V t] (V t) [0..11]
      , binary ("VSCALEF" ++ s) F t
      , imm ("VRNDSCALE" ++ s) F [V t] (V t) [0..255]
      , imm ("VCMP" ++ s) F [V t,V t] Mask [0..31]
      , op ("VBLENDM" ++ s) F [Mask, V t, V t] (V t)
      , ternary ("VFMADDSUB213" ++ s) F t ]
    | (s,t,_) <- floats ]
  , [ op "VCVTDQ2PS" F [V I32] (V F32)
    , op "VCVTUDQ2PS" F [V U32] (V F32)
    , op "VCVTPS2DQ" F [V F32] (V I32)
    , op "VCVTTPS2DQ" F [V F32] (V I32)
    , op "VCVTQQ2PD" DQ [V I64] (V F64)
    , op "VCVTPD2QQ" DQ [V F64] (V I64)
    , op "VCVTTPD2QQ" DQ [V F64] (V I64)
    , op "VCVTPS2PD" F [Half F32] (V F64)
    , op "VCVTPD2PS" F [V F64] (Half F32)
    , op "VCVTPH2PS" F [Half U16] (V F32)
    , imm "VCVTPS2PH" F [V F32] (Half U16) [0..4]
    , op "VCVTNE2PS2BF16" BF16 [V F32,V F32] (V U16)
    , op "VCVTNEPS2BF16" BF16 [V F32] (Half U16)
    , op "VDPBF16PS" BF16 [V F32, V U16, V U16] (V F32) ]
  , [ op ("Reduce" ++ act ++ hsType (V t)) F [V t] (Scalar t)
    | act <- ["Sum","Min","Max"], t <- [I32,I64,F32,F64] ]
  ]
  where
    ints = [("B",I8,U8,BW), ("W",I16,U16,BW), ("D",I32,U32,F), ("Q",I64,U64,F)]
    floats = [("PS",F32,U32), ("PD",F64,U64)]
    op n f as r = Op n f as r Nothing
    imm n f as r is = Op n f as r (Just is)
    unary n f a = op n f [V a] (V a)
    binary n f a = op n f [V a,V a] (V a)
    ternary n f a = op n f [V a,V a,V a] (V a)

-- | The register representation does not change in a bitcast.
bitcasts :: [(String, Shape, Shape)]
bitcasts = [ (hsType (V a) ++ "To" ++ hsType (V b), V a, V b)
           | a <- [minBound..maxBound], b <- [minBound..maxBound], a /= b ]

-- | Append typed entries for the ordinary primop generators.
primops :: [Entry]
primops = Section "Wide SIMD operations" "The arguments are in source order."
        : map simd operations ++ map bitcast bitcasts
  where
    prim n c args res doc =
      PrimOpSpec c (n ++ "#") (foldr TyF (toTy res) (map toTy args)) GenPrimOp doc []
    toTy t = TyApp (TyCon (hsType t ++ "#")) []
    simd (Op n _ args res imm) =
      let nameOf = case res of
            Scalar t -> "h" ++ map toLower (take 3 (drop 6 n)) ++ hsType (V t)
            _ -> map toLower n
      in prim nameOf ("(SimdOp SIMD." ++ n ++ ")")
              (args ++ maybe [] (const [Count]) imm) res
              ("Use the x86-64 native code generator for @" ++ n ++ "@.")
    bitcast (n, src, dst) = prim ("bitcast" ++ n) ("(VecBitcastOp Cast" ++ n ++ ")")
                                 [src] dst "Preserve all bits of the vector."

-- | Generate only the valid bitcast pairs.
primopConstructors :: String
primopConstructors = unlines
  [ "   | SimdOp SIMD.SimdOp"
  , "   | VecBitcastOp VecBitcast"
  , ""
  , "data VecBitcast = " ++ intercalate " | " [ "Cast" ++ n | (n,_,_) <- bitcasts ] ]

-- | Generate the Cmm type and feature information from the public signatures.
machOps :: String
machOps = unlines $
  [ "-- | Native SIMD register operations. See Note [Mixed SIMD signatures] in genprimopcode."
  , "data SimdOp = " ++ intercalate " | " [ n | Op n _ _ _ _ <- operations ]
  , "  deriving (Eq, Ord, Enum, Bounded, Show)"
  , ""
  , "-- | Register types, without any immediate."
  , "simdOpType :: SimdOp -> ([CmmType], CmmType)" ]
  ++ [ "simdOpType " ++ n ++ " = ([" ++ intercalate ", " (map cmmType as)
       ++ "], " ++ cmmType r ++ ")" | Op n _ as r _ <- operations ]
  ++ ["", "-- | Required instruction set in addition to AVX-512F."
     , "simdOpFeature :: SimdOp -> CpuFeature"]
  ++ [ "simdOpFeature " ++ n ++ " = Feat_" ++ cpu f | Op n f _ _ _ <- operations ]
  ++ ["", "-- | Valid literal values of the last argument, if required."
     , "simdOpImmediate :: SimdOp -> Maybe [Integer]"]
  ++ [ "simdOpImmediate " ++ n ++ " = Just " ++ render is | Op n _ _ _ (Just is) <- operations ]
  ++ ["simdOpImmediate _ = Nothing"]
  where
    cpu GFNI = "GFNI"
    cpu VPCLMULQDQ = "VPCLMULQDQ"
    cpu f = "AVX512" ++ show f
    render [0,1,16,17] = "[0,1,16,17]"
    render is = "[0.." ++ show (last is) ++ "]"
