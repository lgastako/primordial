{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Lowering "Primordial.Codegen.Core" to a WasmGC module.
--
-- Representation (everything is a @(ref null eq)@, uniformly):
--
-- * integers and characters: a struct holding an @i64@;
-- * strings: an @i8@ array of UTF-8 bytes;
-- * constructors (and tuples, and booleans): a struct of a tag and a fields
--   array;
-- * functions: a closure struct of a code reference and an environment
--   array; every function takes one argument, and multi-argument functions
--   are curried. Calls in tail position are tail calls.
--
-- The module imports nothing. It exports @init@ (run once before anything
-- else), getters for requested globals, @apply@, and accessors so that a host
-- can build and inspect values.
module Primordial.Codegen.Wasm
  ( lowerProgram
  ) where

import Primordial.Prelude

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Text       as T

import Primordial.Codegen.Core    ( CPat(..)
                                  , Core(..)
                                  , Prim(..)
                                  , freeLocals
                                  , globalRefs
                                  )
import Primordial.Codegen.Desugar ( Program( Program ) )
import Primordial.Syntax.Deps     ( components )
import Primordial.Wasm.Encode

-- * Fixed type indices

tArr, tCon, tInt, tBytes, tFn, tClo :: Int
tArr = 0
tCon = 1
tInt = 2
tBytes = 3
tFn = 4
tClo = 5

eqr :: ValType
eqr = RefNull HEq

baseTypes :: [TypeDef]
baseTypes =
  [ TArray (FVal eqr Mutable)
  , TStruct [FVal I32 Immutable, FVal (Ref (HIdx tArr)) Immutable]
  , TStruct [FVal I64 Immutable]
  , TArray (FI8 Mutable)
  , TFunc [Ref (HIdx tArr), eqr] [eqr]
  , TStruct [FVal (Ref (HIdx tFn)) Immutable, FVal (Ref (HIdx tArr)) Immutable]
  ]

-- * Fixed function indices (the runtime library comes first)

fApply, fCmp, fStrFromList, fStrAppend, fStrSlice, fDivFloor, fModFloor :: Int
fApply = 0
fCmp = 1
fStrFromList = 2
fStrAppend = 3
fStrSlice = 4
fDivFloor = 5
fModFloor = 6

-- | The index of the first function that isn't part of the runtime library.
firstUserFn :: Int
firstUserFn = 20

-- | The global that holds the message of the last runtime error.
gErr :: Int
gErr = 0

-- * Generation state

data FnCtx = FnCtx
  { fcLocals :: [ValType]       -- ^ locals after the parameters, reversed
  , fcNext   :: !Int
  , fcMap    :: Map Int Int     -- ^ core variable to wasm local
  , fcDepth  :: !Int            -- ^ enclosing structured blocks
  , fcFails  :: [Int]           -- ^ depth levels of the failure labels
  }

data S = S
  { sTypes   :: [TypeDef]       -- ^ in index order
  , sFuncs   :: Map Int (Int, FuncBody)
  , sNextFn  :: !Int
  , sData    :: [ByteString]    -- ^ reversed
  , sGlobals :: Map Text Int
  , sFn      :: FnCtx
  }

type G = State S

newCtx :: Int -> FnCtx
newCtx nparams = FnCtx [] nparams Map.empty 0 []

-- | The index of a function type, adding it if needed.
funcType :: [ValType] -> [ValType] -> G Int
funcType ps rs = do
  ts <- gets sTypes
  let t = TFunc ps rs
  case lookupIdx t ts of
    Just i  -> pure i
    Nothing -> do
      modify (\s -> s { sTypes = ts <> [t] })
      pure (length ts)
  where
    lookupIdx t ts = fmap fst (find ((== t) . snd) (zip [0 ..] ts))

modifyFn :: (FnCtx -> FnCtx) -> G ()
modifyFn f = modify (\s -> s { sFn = f (sFn s) })

freshLocal :: ValType -> G Int
freshLocal t = do
  ctx <- gets sFn
  let i = fcNext ctx
  modifyFn (\c -> c { fcLocals = t : fcLocals c, fcNext = i + 1 })
  pure i

-- | A wasm local for a core variable.
bindLocal :: Int -> G Int
bindLocal v = do
  w <- freshLocal eqr
  modifyFn (\c -> c { fcMap = Map.insert v w (fcMap c) })
  pure w

localOf :: Int -> G Int
localOf v = gets (Map.lookup v . fcMap . sFn) >>= \case
  Just w  -> pure w
  Nothing -> panic ("Primordial.Codegen.Wasm: unbound core variable " <> show v)

addData :: ByteString -> G Int
addData b = do
  n <- gets (length . sData)
  modify (\s -> s { sData = b : sData s })
  pure n

-- | Run a generator one structured block deeper.
nested :: Int -> G a -> G a
nested n g = do
  modifyFn (\c -> c { fcDepth = fcDepth c + n })
  r <- g
  modifyFn (\c -> c { fcDepth = fcDepth c - n })
  pure r

-- * Instruction shorthands

i32ne, i32ltS, i32gtS, i32leS, i32geS, i32ltU, i32gtU, i32add, i32sub, i32eqz :: Instr
i32eqz = I32Op 0x45
i32ne = I32Op 0x47
i32ltS = I32Op 0x48
i32ltU = I32Op 0x49
i32gtS = I32Op 0x4A
i32gtU = I32Op 0x4B
i32leS = I32Op 0x4C
i32geS = I32Op 0x4E
i32add = I32Op 0x6A
i32sub = I32Op 0x6B

i64ne, i64ltS, i64gtS, i64add, i64sub, i64mul, i64divS, i64remS, i64and, i64or, i64xor, i64shl, i64shrS :: Instr
i64ne = I64Op 0x52
i64ltS = I64Op 0x53
i64gtS = I64Op 0x55
i64add = I64Op 0x7C
i64sub = I64Op 0x7D
i64mul = I64Op 0x7E
i64divS = I64Op 0x7F
i64remS = I64Op 0x81
i64and = I64Op 0x83
i64or = I64Op 0x84
i64xor = I64Op 0x85
i64shl = I64Op 0x86
i64shrS = I64Op 0x87

wrap, extendU :: Instr
wrap = I32Op 0xA7      -- i32.wrap_i64
extendU = I64Op 0xAD   -- i64.extend_i32_u

castTo :: Int -> Instr
castTo t = RefCast False (HIdx t)

unboxInt :: [Instr]
unboxInt = [castTo tInt, StructGet tInt 0]

boxInt :: [Instr]
boxInt = [StructNew tInt]

-- | The sign of a comparison of two i32 locals, as -1, 0 or 1.
sign32 :: Instr -> Instr -> Int -> Int -> [Instr]
sign32 gt lt a b =
  [LocalGet a, LocalGet b, gt, LocalGet a, LocalGet b, lt, i32sub]

sign64 :: Int -> Int -> [Instr]
sign64 a b = [LocalGet a, LocalGet b, i64gtS, LocalGet a, LocalGet b, i64ltS, i32sub]

-- * The runtime library

runtimeFuncs :: G [(Int, FuncBody)]
runtimeFuncs = do
  tEE_E  <- funcType [eqr, eqr] [eqr]
  tEE_I  <- funcType [eqr, eqr] [I32]
  tE_E   <- funcType [eqr] [eqr]
  tEEE_E <- funcType [eqr, eqr, eqr] [eqr]
  tLL_L  <- funcType [I64, I64] [I64]
  tE_I   <- funcType [eqr] [I32]
  tEI_E  <- funcType [eqr, I32] [eqr]
  tII_E  <- funcType [I32, I32] [eqr]
  tEIE_V <- funcType [eqr, I32, eqr] []
  tE_L   <- funcType [eqr] [I64]
  tL_E   <- funcType [I64] [eqr]
  tI_E   <- funcType [I32] [eqr]
  tEI_I  <- funcType [eqr, I32] [I32]
  tEII_V <- funcType [eqr, I32, I32] []
  t0_E   <- funcType [] [eqr]
  let fn t ls code = (t, FuncBody ls code)
      con = [castTo tCon]
  pure
    [ -- 0: apply
      fn tEE_E [RefNull (HIdx tClo)]
        [ LocalGet 0, castTo tClo, LocalTee 2, StructGet tClo 1, LocalGet 1
        , LocalGet 2, StructGet tClo 0, ReturnCallRef tFn ]
    , -- 1: cmp
      fn tEE_I
        [ I32, I32, I32, I32, I64, I64
        , RefNull (HIdx tCon), RefNull (HIdx tCon)
        , RefNull (HIdx tArr), RefNull (HIdx tArr)
        , RefNull (HIdx tBytes), RefNull (HIdx tBytes) ]
        ( [ LocalGet 0, RefTest False (HIdx tInt)
          , If BtEmpty
              ( [ LocalGet 0 ] <> unboxInt <> [ LocalSet 6, LocalGet 1 ] <> unboxInt
                <> [ LocalSet 7 ] <> sign64 6 7 <> [ Return ] ) []
          , LocalGet 0, RefTest False (HIdx tBytes)
          , If BtEmpty
              ( [ LocalGet 0, castTo tBytes, LocalSet 12
                , LocalGet 1, castTo tBytes, LocalSet 13
                , LocalGet 12, ArrayLen, LocalGet 13, ArrayLen, i32ltS
                , If (BtVal I32) [LocalGet 12, ArrayLen] [LocalGet 13, ArrayLen]
                , LocalSet 3
                , I32Const 0, LocalSet 2
                , Block BtEmpty
                    [ Loop BtEmpty
                        ( [ LocalGet 2, LocalGet 3, i32geS, BrIf 1
                          , LocalGet 12, LocalGet 2, ArrayGetU tBytes, LocalSet 4
                          , LocalGet 13, LocalGet 2, ArrayGetU tBytes, LocalSet 5
                          , LocalGet 4, LocalGet 5, i32ne
                          , If BtEmpty (sign32 i32gtU i32ltU 4 5 <> [Return]) []
                          , LocalGet 2, I32Const 1, i32add, LocalSet 2
                          , Br 0 ] ) ]
                , LocalGet 12, ArrayLen, LocalGet 13, ArrayLen, i32gtS
                , LocalGet 12, ArrayLen, LocalGet 13, ArrayLen, i32ltS
                , i32sub, Return ] ) []
          , LocalGet 0 ] <> con <> [ LocalSet 8, LocalGet 1 ] <> con <> [ LocalSet 9
          , LocalGet 8, StructGet tCon 0, LocalGet 9, StructGet tCon 0, i32ne
          , If BtEmpty
              [ LocalGet 8, StructGet tCon 0, LocalGet 9, StructGet tCon 0, i32gtS
              , LocalGet 8, StructGet tCon 0, LocalGet 9, StructGet tCon 0, i32ltS
              , i32sub, Return ] []
          , LocalGet 8, StructGet tCon 1, LocalSet 10
          , LocalGet 9, StructGet tCon 1, LocalSet 11
          , LocalGet 10, ArrayLen, LocalSet 3
          , I32Const 0, LocalSet 2
          , Block BtEmpty
              [ Loop BtEmpty
                  [ LocalGet 2, LocalGet 3, i32geS, BrIf 1
                  , LocalGet 10, LocalGet 2, ArrayGet tArr
                  , LocalGet 11, LocalGet 2, ArrayGet tArr
                  , Call fCmp, LocalSet 4
                  , LocalGet 4, If BtEmpty [LocalGet 4, Return] []
                  , LocalGet 2, I32Const 1, i32add, LocalSet 2
                  , Br 0 ] ]
          , I32Const 0 ] )
    , -- 2: strFromList
      fn tE_E [I32, I32, eqr, RefNull (HIdx tBytes)]
        ( [ I32Const 0, LocalSet 1, LocalGet 0, LocalSet 3
          , Block BtEmpty
              [ Loop BtEmpty
                  ( [ LocalGet 3, castTo tCon, StructGet tCon 0, i32eqz, BrIf 1
                    , LocalGet 1, I32Const 1, i32add, LocalSet 1
                    , LocalGet 3, castTo tCon, StructGet tCon 1, I32Const 1, ArrayGet tArr
                    , LocalSet 3, Br 0 ] ) ]
          , LocalGet 1, ArrayNewDefault tBytes, LocalSet 4
          , I32Const 0, LocalSet 2, LocalGet 0, LocalSet 3
          , Block BtEmpty
              [ Loop BtEmpty
                  ( [ LocalGet 3, castTo tCon, StructGet tCon 0, i32eqz, BrIf 1
                    , LocalGet 4, LocalGet 2
                    , LocalGet 3, castTo tCon, StructGet tCon 1, I32Const 0, ArrayGet tArr ]
                    <> unboxInt <>
                    [ wrap, ArraySet tBytes
                    , LocalGet 2, I32Const 1, i32add, LocalSet 2
                    , LocalGet 3, castTo tCon, StructGet tCon 1, I32Const 1, ArrayGet tArr
                    , LocalSet 3, Br 0 ] ) ]
          , LocalGet 4 ] )
    , -- 3: strAppend
      fn tEE_E
        [ RefNull (HIdx tBytes), RefNull (HIdx tBytes), RefNull (HIdx tBytes), I32, I32 ]
        [ LocalGet 0, castTo tBytes, LocalSet 2, LocalGet 1, castTo tBytes, LocalSet 3
        , LocalGet 2, ArrayLen, LocalSet 5, LocalGet 3, ArrayLen, LocalSet 6
        , LocalGet 5, LocalGet 6, i32add, ArrayNewDefault tBytes, LocalSet 4
        , LocalGet 4, I32Const 0, LocalGet 2, I32Const 0, LocalGet 5, ArrayCopy tBytes tBytes
        , LocalGet 4, LocalGet 5, LocalGet 3, I32Const 0, LocalGet 6, ArrayCopy tBytes tBytes
        , LocalGet 4 ]
    , -- 4: strSlice
      fn tEEE_E [I32, I32, RefNull (HIdx tBytes)]
        ( [ LocalGet 1 ] <> unboxInt <> [ wrap, LocalSet 3, LocalGet 2 ] <> unboxInt
          <> [ wrap, LocalSet 4
             , LocalGet 4, ArrayNewDefault tBytes, LocalSet 5
             , LocalGet 5, I32Const 0, LocalGet 0, castTo tBytes, LocalGet 3, LocalGet 4
             , ArrayCopy tBytes tBytes
             , LocalGet 5 ] )
    , -- 5: divFloor
      fn tLL_L [I64, I64]
        [ LocalGet 0, LocalGet 1, i64divS, LocalSet 2
        , LocalGet 0, LocalGet 1, i64remS, LocalSet 3
        , LocalGet 2
        , LocalGet 3, I64Const 0, i64ne
        , LocalGet 3, LocalGet 1, i64xor, I64Const 0, i64ltS, I32Op 0x71
        , extendU, i64sub ]
    , -- 6: modFloor
      fn tLL_L [I64]
        [ LocalGet 0, LocalGet 1, i64remS, LocalSet 2
        , LocalGet 2
        , LocalGet 2, I64Const 0, i64ne
        , LocalGet 2, LocalGet 1, i64xor, I64Const 0, i64ltS, I32Op 0x71
        , If (BtVal I64) [LocalGet 1] [I64Const 0]
        , i64add ]
    , -- 7: con_tag
      fn tE_I [] ([LocalGet 0] <> con <> [StructGet tCon 0])
        , -- 8: con_field
          fn tEI_E [] ([LocalGet 0] <> con <> [StructGet tCon 1, LocalGet 1, ArrayGet tArr])
        , -- 9: con_len
          fn tE_I [] ([LocalGet 0] <> con <> [StructGet tCon 1, ArrayLen])
        , -- 10: con_new
          fn tII_E [] [LocalGet 0, LocalGet 1, ArrayNewDefault tArr, StructNew tCon]
        , -- 11: con_set
          fn tEIE_V [] ([LocalGet 0] <> con <> [StructGet tCon 1, LocalGet 1, LocalGet 2, ArraySet tArr])
        , -- 12: int_val
          fn tE_L [] ([LocalGet 0] <> unboxInt)
        , -- 13: int_new
          fn tL_E [] [LocalGet 0, StructNew tInt]
        , -- 14: str_len
          fn tE_I [] [LocalGet 0, castTo tBytes, ArrayLen]
        , -- 15: str_at
          fn tEI_I [] [LocalGet 0, castTo tBytes, LocalGet 1, ArrayGetU tBytes]
        , -- 16: str_new
          fn tI_E [] [LocalGet 0, ArrayNewDefault tBytes]
        , -- 17: str_set
          fn tEII_V [] [LocalGet 0, castTo tBytes, LocalGet 1, LocalGet 2, ArraySet tBytes]
        , -- 18: kind
          fn tE_I []
            [ LocalGet 0, RefTest False (HIdx tInt)
            , If (BtVal I32) [I32Const 0]
                [ LocalGet 0, RefTest False (HIdx tBytes)
                , If (BtVal I32) [I32Const 1]
                    [ LocalGet 0, RefTest False (HIdx tCon)
                    , If (BtVal I32) [I32Const 2] [I32Const 3] ] ] ]
        , -- 19: last_error
          fn t0_E [] [GlobalGet gErr]
    ]

-- | The exported runtime functions, by function index.
runtimeExports :: [Export]
runtimeExports =
  [ Export "apply" ExFunc fApply
  , Export "con_tag" ExFunc 7
  , Export "con_field" ExFunc 8
  , Export "con_len" ExFunc 9
  , Export "con_new" ExFunc 10
  , Export "con_set" ExFunc 11
  , Export "int_val" ExFunc 12
  , Export "int_new" ExFunc 13
  , Export "str_len" ExFunc 14
  , Export "str_at" ExFunc 15
  , Export "str_new" ExFunc 16
  , Export "str_set" ExFunc 17
  , Export "kind" ExFunc 18
  , Export "last_error" ExFunc 19
  ]

-- * Lowering core

-- | Generate an expression that leaves its value on the stack, or (in tail
-- position) returns it.
gen :: Bool -> Core -> G [Instr]
gen tl = \case
  CLocal v -> (\w -> [LocalGet w]) <$> localOf v
  CGlobal n -> do
    g <- gets (Map.lookup n . sGlobals)
    case g of
      Just i  -> pure [GlobalGet i]
      Nothing -> panic ("Primordial.Codegen.Wasm: unknown global " <> n)
  CInt n -> pure [I64Const n, StructNew tInt]
  CStr b -> strLit b
  CApp f args -> do
    f'    <- gen False f
    steps <- for (zip [1 :: Int ..] args) $ \(k, a) -> do
      a' <- gen False a
      pure (a' <> [if tl && k == length args then ReturnCall fApply else Call fApply])
    pure (f' <> concat steps)
  CLam ps b -> lambda ps b
  CLet v r b -> do
    r' <- gen False r
    w  <- bindLocal v
    b' <- gen tl b
    pure (r' <> [LocalSet w] <> b')
  CLetRec bs body -> do
    ws <- for bs (\(v, _) -> bindLocal v)
    mk <- for (zip ws bs) $ \(w, (_, l)) -> do
      let fvs = Set.toList (freeLocals l)
      k <- liftLambda l fvs
      pure ( [RefFunc k, I32Const (fromIntegral (length fvs)), ArrayNewDefault tArr, StructNew tClo, LocalSet w]
           , (w, fvs) )
    fills <- fmap concat . for mk $ \(_, (w, fvs)) ->
      fmap concat . for (zip [0 :: Int ..] fvs) $ \(j, fv) -> do
        src <- localOf fv
        pure [ LocalGet w, castTo tClo, StructGet tClo 1, I32Const (fromIntegral j)
             , LocalGet src, ArraySet tArr ]
    body' <- gen tl body
    pure (concatMap fst mk <> fills <> body')
  CCon tag fs -> do
    fs' <- traverse (gen False) fs
    pure ([I32Const (fromIntegral tag)] <> concat fs'
          <> [ArrayNewFixed tArr (length fs), StructNew tCon])
  CPrim p args -> prim p args
  CIf c t e -> do
    c' <- cond c
    t' <- nested 1 (gen tl t)
    e' <- nested 1 (gen tl e)
    pure (c' <> [If (BtVal eqr) t' e'])
  CMatch v p b -> do
    w  <- localOf v
    p' <- pat w p
    b' <- gen tl b
    pure (p' <> b')
  CGuard c b -> do
    c' <- cond c
    d  <- failDepth
    b' <- gen tl b
    pure (c' <> [i32eqz, BrIf d] <> b')
  CAlt a b -> do
    saved <- gets (fcFails . sFn)
    depth <- gets (fcDepth . sFn)
    modifyFn (\c -> c { fcFails = (depth + 2) : saved })
    a' <- nested 2 (gen tl a)
    modifyFn (\c -> c { fcFails = saved })
    b' <- nested 1 (gen tl b)
    pure [Block (BtVal eqr) ([Block BtEmpty (a' <> [Br 1])] <> b')]
  CFail -> (\d -> [Br d]) <$> failDepth
  CError msg -> do
    m <- strLit (encodeUtf8 msg)
    pure (m <> [GlobalSet gErr, Unreachable])

failDepth :: G Int
failDepth = do
  c <- gets sFn
  case fcFails c of
    (l : _) -> pure (fcDepth c - l)
    []      -> panic "Primordial.Codegen.Wasm: failure outside an alternative"

strLit :: ByteString -> G [Instr]
strLit b = do
  i <- addData b
  pure [I32Const 0, I32Const (fromIntegral (BS.length b)), ArrayNewData tBytes i]

-- | An expression of type Bool as an i32.
cond :: Core -> G [Instr]
cond = \case
  CPrim p [a, b] | Just test <- compareOp p -> do
    a' <- gen False a
    b' <- gen False b
    pure (a' <> b' <> [Call fCmp] <> test)
  c -> do
    c' <- gen False c
    pure (c' <> [castTo tCon, StructGet tCon 0])

compareOp :: Prim -> Maybe [Instr]
compareOp = \case
  PEq -> Just [i32eqz]
  PNe -> Just [I32Const 0, i32ne]
  PLt -> Just [I32Const 0, i32ltS]
  PLe -> Just [I32Const 0, i32leS]
  PGt -> Just [I32Const 0, i32gtS]
  PGe -> Just [I32Const 0, i32geS]
  _   -> Nothing

prim :: Prim -> [Core] -> G [Instr]
prim p args = case (p, args) of
  _ | Just test <- compareOp p, [a, b] <- args -> do
        a' <- gen False a
        b' <- gen False b
        pure (a' <> b' <> [Call fCmp] <> test <> [ArrayNewFixed tArr 0, StructNew tCon])
  (PAdd, [a, b]) -> arith i64add a b
  (PSub, [a, b]) -> arith i64sub a b
  (PMul, [a, b]) -> arith i64mul a b
  (PDiv, [a, b]) -> do
    a' <- int a; b' <- int b
    pure (a' <> b' <> [Call fDivFloor] <> boxInt)
  (PMod, [a, b]) -> do
    a' <- int a; b' <- int b
    pure (a' <> b' <> [Call fModFloor] <> boxInt)
  (PNeg, [a]) -> do
    a' <- int a
    pure ([I64Const 0] <> a' <> [i64sub] <> boxInt)
  (PBitAnd, [a, b]) -> arith i64and a b
  (PBitOr, [a, b]) -> arith i64or a b
  (PShl, [a, b]) -> arith i64shl a b
  (PShr, [a, b]) -> arith i64shrS a b
  (PStrLen, [a]) -> do
    a' <- gen False a
    pure (a' <> [castTo tBytes, ArrayLen, extendU] <> boxInt)
  (PStrAt, [s, i]) -> do
    s' <- gen False s
    i' <- int i
    pure (s' <> [castTo tBytes] <> i' <> [wrap, ArrayGetU tBytes, extendU] <> boxInt)
  (PStrFromList, [l]) -> (<> [Call fStrFromList]) <$> gen False l
  (PStrAppend, [a, b]) -> do
    a' <- gen False a; b' <- gen False b
    pure (a' <> b' <> [Call fStrAppend])
  (PStrSlice, [s, i, n]) -> do
    s' <- gen False s; i' <- gen False i; n' <- gen False n
    pure (s' <> i' <> n' <> [Call fStrSlice])
  _ -> panic ("Primordial.Codegen.Wasm: bad primitive application " <> show p)
  where
    int a = (<> unboxInt) <$> gen False a
    arith op a b = do
      a' <- int a
      b' <- int b
      pure (a' <> b' <> [op] <> boxInt)

-- | Test a pattern against the value in a local, branching to the failure
-- label on mismatch and binding variables.
pat :: Int -> CPat -> G [Instr]
pat w = \case
  CPAny -> pure []
  CPBind v -> do
    w' <- bindLocal v
    pure [LocalGet w, LocalSet w']
  CPInt n -> do
    d <- failDepth
    pure ([LocalGet w] <> unboxInt <> [I64Const n, i64ne, BrIf d])
  CPStr b -> do
    d <- failDepth
    s <- strLit b
    pure ([LocalGet w] <> s <> [Call fCmp, BrIf d])
  CPCon tag multi subs -> do
    d <- failDepth
    let test | multi     = [LocalGet w, castTo tCon, StructGet tCon 0, I32Const (fromIntegral tag), i32ne, BrIf d]
             | otherwise = []
    fields <- for (zip [0 :: Int ..] subs) $ \(k, sp) -> case sp of
      CPAny -> pure []
      CPBind v -> do
        w' <- bindLocal v
        pure [ LocalGet w, castTo tCon, StructGet tCon 1, I32Const (fromIntegral k)
             , ArrayGet tArr, LocalSet w' ]
      _ -> do
        t   <- freshLocal eqr
        sub <- pat t sp
        pure ([ LocalGet w, castTo tCon, StructGet tCon 1, I32Const (fromIntegral k)
              , ArrayGet tArr, LocalSet t ] <> sub)
    pure (test <> concat fields)

-- * Closures

-- | Build a closure for a lambda, capturing its free variables.
lambda :: [Int] -> Core -> G [Instr]
lambda ps b = do
  let l   = CLam ps b
      fvs = Set.toList (freeLocals l)
  k   <- liftLambda l fvs
  cap <- for fvs localOf
  pure ([RefFunc k] <> map LocalGet cap <> [ArrayNewFixed tArr (length fvs), StructNew tClo])

-- | Compile a lambda to a top-level function taking its environment and its
-- first argument; returns the function's index. Further parameters become
-- nested lambdas.
liftLambda :: Core -> [Int] -> G Int
liftLambda l fvs = do
  (p, body) <- case l of
    CLam [x] b       -> pure (x, b)
    CLam (x : xs) b  -> pure (x, CLam xs b)
    _                -> panic "Primordial.Codegen.Wasm: liftLambda of a non-lambda"
  k <- gets sNextFn
  modify (\s -> s { sNextFn = k + 1 })
  saved <- gets sFn
  modify (\s -> s { sFn = (newCtx 2) { fcMap = Map.singleton p 1 } })
  loads <- for (zip [0 :: Int ..] fvs) $ \(j, fv) -> do
    w <- bindLocal fv
    pure [LocalGet 0, I32Const (fromIntegral j), ArrayGet tArr, LocalSet w]
  code <- gen True body
  ctx  <- gets sFn
  modify (\s -> s { sFn = saved
                   , sFuncs = Map.insert k (tFn, FuncBody (reverse (fcLocals ctx)) (concat loads <> code)) (sFuncs s) })
  pure k

-- * Whole programs

-- | Lower a program to a module. The requested globals get @get_<name>@
-- exports.
lowerProgram :: [Text] -> Program -> Either Text ByteString
lowerProgram exported (Program globals) = do
  order <- initOrder globals
  let names   = map fst globals
      gmap    = Map.fromList (zip names [1 ..])
      defs    = Map.fromList globals
      lambdas = [ n | (n, CLam _ _) <- globals ]
      cafs    = [ n | n <- order, Map.lookup n defs & maybe False (not . isLam) ]
      st0     = S { sTypes = baseTypes, sFuncs = Map.empty, sNextFn = firstUserFn
                  , sData = [], sGlobals = gmap, sFn = newCtx 0 }
      (res, st) = runState build st0
      build = do
        rt <- runtimeFuncs
        tInit <- funcType [] []
        tGet  <- funcType [] [eqr]
        initCode <- fmap concat . for [ (n, c) | n <- lambdas <> cafs, Just c <- [Map.lookup n defs] ] $ \(n, c) -> do
          code <- case c of
            CLam ps b -> lambda ps b
            _         -> gen False c
          pure (code <> [GlobalSet (gmap Map.! n)])
        ctx <- gets sFn
        let initFn = (tInit, FuncBody (reverse (fcLocals ctx)) initCode)
        pure (rt, initFn, tGet)
  (rt, initFn, tGet) <- pure res
  let userFns   = Map.toAscList (sFuncs st)
      initIdx   = firstUserFn + length userFns
      getters   = [ (tGet, FuncBody [] [GlobalGet g]) | n <- exported, Just g <- [Map.lookup n gmap] ]
      getterIdx = zip [initIdx + 1 ..] [ n | n <- exported, Map.member n gmap ]
      funcs     = rt <> map snd userFns <> [initFn] <> getters
      exports   = runtimeExports
        <> [Export "init" ExFunc initIdx]
        <> [ Export ("get_" <> n) ExFunc i | (i, n) <- getterIdx ]
      globalsW  = Global eqr Mutable [RefNullI HEq] : [ Global eqr Mutable [RefNullI HEq] | _ <- names ]
  when (sort (map fst userFns) /= [firstUserFn .. firstUserFn + length userFns - 1]) $
    Left "internal error: function indices are not contiguous"
  pure . encodeModule $ WasmModule
    { wmTypes   = sTypes st
    , wmFuncs   = funcs
    , wmGlobals = globalsW
    , wmExports = exports
    , wmData    = map DataSeg (reverse (sData st))
    }
  where
    isLam = \case CLam _ _ -> True; _ -> False

-- | The order to evaluate non-function globals in: dependencies first, and
-- an error for a cycle that includes a value (which would need laziness).
initOrder :: [(Text, Core)] -> Either Text [Text]
initOrder globals = do
  let names = Set.fromList (map fst globals)
      nodes = [ (n, n, Set.toList (globalRefs c `Set.intersection` names)) | (n, c) <- globals ]
      isLam n = case Map.lookup n (Map.fromList globals) of
        Just (CLam _ _) -> True
        _               -> False
  fmap concat . for (components nodes) $ \(grp, cyclic) ->
    if cyclic && not (all isLam grp)
      then Left ("recursive value bindings need laziness: " <> T.intercalate ", " grp)
      else Right grp
