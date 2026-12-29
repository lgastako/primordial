{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE MultiWayIf        #-}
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
--   are curried. Calls in tail position are tail calls;
-- * thunks (delayed expressions): a mutable struct of a code reference and a
--   payload. Before evaluation the payload is the environment, during it
--   null, and afterwards the code is null and the payload is the value.
--
-- Evaluation follows one rule: calling a function, or running a thunk's code,
-- returns an evaluated value, never a thunk. Variables, constructor fields and
-- arguments may hold thunks, and are passed to @force@ where the value is
-- needed. 'gen' generates code that evaluates and 'delay' code that may not.
--
-- The module imports nothing. It exports @init@ (run once before anything
-- else), getters for requested globals, @apply@, and accessors so that a host
-- can build and inspect values. The accessors evaluate, so the host never sees
-- a thunk; it does mean that any of them can run program code, and trap.
module Primordial.Codegen.Wasm
  ( lowerProgram
  ) where

import Primordial.Prelude

import Data.List ( zip3 )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set

import Primordial.Codegen.Core       ( CPat(..)
                                     , Core(..)
                                     , Prim(..)
                                     , freeLocals
                                     )
import Primordial.Codegen.Desugar    ( Program( Program ) )
import Primordial.Codegen.Strictness ( Demand
                                     , Signatures
                                     , argDemands
                                     , demand
                                     , demands
                                     , noDemand
                                     , signatures
                                     )
import Primordial.Wasm.Encode

-- * Fixed type indices

tArr, tCon, tInt, tBytes, tFn, tClo, tThunkFn, tThunk :: Int
tArr = 0
tCon = 1
tInt = 2
tBytes = 3
tFn = 4
tClo = 5
tThunkFn = 6
tThunk = 7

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
  , TFunc [Ref (HIdx tArr)] [eqr]
  , TStruct [FVal (RefNull (HIdx tThunkFn)) Mutable, FVal eqr Mutable]
  ]

-- * Fixed function indices (the runtime library comes first)

fApply, fCmp, fStrFromList, fStrAppend, fStrSlice, fDivFloor, fModFloor,
  fForce, fRunThunk, fHostApply, fPeek :: Int
fApply = 0
fCmp = 1
fStrFromList = 2
fStrAppend = 3
fStrSlice = 4
fDivFloor = 5
fModFloor = 6
fForce = 20
fRunThunk = 21
fHostApply = 22
fPeek = 23

-- | The index of the first function that isn't part of the runtime library.
firstUserFn :: Int
firstUserFn = 24

-- | The global that holds the message of the last runtime error.
gErr :: Int
gErr = 0

-- * Generation state

data FnCtx = FnCtx
  { fcLocals :: [ValType]       -- ^ locals after the parameters, reversed
  , fcNext   :: !Int
  , fcMap    :: Map Int Int     -- ^ core variable to wasm local
  , fcDepth  :: !Int            -- ^ enclosing structured blocks
  , fcFails  :: [Fail]          -- ^ the enclosing alternatives, innermost first
  , fcEvaluated :: Set Int      -- ^ wasm locals known not to hold a thunk
  }

-- | Where to go when a pattern or guard fails.
data Fail = Fail
  { flLevel     :: !Int             -- ^ the depth level of the label
  , flDemand    :: Demand           -- ^ what the code there evaluates
  , flEvaluated :: Maybe (Set Int)  -- ^ locals evaluated on every branch there so far
  }

data S = S
  { sTypes   :: [TypeDef]       -- ^ in index order
  , sFuncs   :: Map Int (Int, FuncBody)
  , sNextFn  :: !Int
  , sData    :: [ByteString]    -- ^ reversed
  , sGlobals :: Map Text Int
  , sLambdas :: Set Text        -- ^ the globals that are functions
  , sSigs    :: Signatures
  , sFn      :: FnCtx
  }

type G = State S

newCtx :: Int -> FnCtx
newCtx nparams = FnCtx [] nparams Map.empty 0 [] Set.empty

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

-- | Make a core variable another name for an existing wasm local. Locals only
-- change by being evaluated in place, so sharing one is safe.
alias :: Int -> Int -> G ()
alias v w = modifyFn (\c -> c { fcMap = Map.insert v w (fcMap c) })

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

i32ne, i32ltS, i32gtS, i32leS, i32geS, i32ltU, i32gtU, i32add, i32sub, i32eq, i32eqz, i32and :: Instr
i32eqz = I32Op 0x45
i32eq = I32Op 0x46
i32ne = I32Op 0x47
i32ltS = I32Op 0x48
i32ltU = I32Op 0x49
i32gtS = I32Op 0x4A
i32gtU = I32Op 0x4B
i32leS = I32Op 0x4C
i32geS = I32Op 0x4E
i32add = I32Op 0x6A
i32sub = I32Op 0x6B
i32and = I32Op 0x71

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
  tT_E   <- funcType [Ref (HIdx tThunk)] [eqr]
  let fn t ls code = (t, FuncBody ls code)
      con = [castTo tCon]
      forced = [LocalGet 0, Call fForce]
  loopMsg <- strLit "a value depends on itself"
  funMsg  <- strLit "functions can't be compared"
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
        ( [ LocalGet 0, Call fForce, LocalSet 0, LocalGet 1, Call fForce, LocalSet 1
          , LocalGet 0, RefTest False (HIdx tInt)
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
          , LocalGet 0, RefTest False (HIdx tClo)
          , If BtEmpty (funMsg <> [GlobalSet gErr, Unreachable]) []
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
                    -- The last field is a tail call, so long lists are fine.
                  , LocalGet 2, I32Const 1, i32add, LocalGet 3, i32eq
                  , If BtEmpty
                      [ LocalGet 10, LocalGet 2, ArrayGet tArr
                      , LocalGet 11, LocalGet 2, ArrayGet tArr
                      , ReturnCall fCmp ] []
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
                  ( [ LocalGet 3, Call fForce, LocalTee 3
                    , castTo tCon, StructGet tCon 0, i32eqz, BrIf 1
                    , LocalGet 1, I32Const 1, i32add, LocalSet 1
                    , LocalGet 3, castTo tCon, StructGet tCon 1, I32Const 1, ArrayGet tArr
                    , LocalSet 3, Br 0 ] ) ]
          , LocalGet 1, ArrayNewDefault tBytes, LocalSet 4
          , I32Const 0, LocalSet 2, LocalGet 0, LocalSet 3
          , Block BtEmpty
              [ Loop BtEmpty
                  ( [ LocalGet 3, Call fForce, LocalTee 3
                    , castTo tCon, StructGet tCon 0, i32eqz, BrIf 1
                    , LocalGet 4, LocalGet 2
                    , LocalGet 3, castTo tCon, StructGet tCon 1, I32Const 0, ArrayGet tArr
                    , Call fForce ]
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
        , LocalGet 3, LocalGet 1, i64xor, I64Const 0, i64ltS, i32and
        , extendU, i64sub ]
    , -- 6: modFloor
      fn tLL_L [I64]
        [ LocalGet 0, LocalGet 1, i64remS, LocalSet 2
        , LocalGet 2
        , LocalGet 2, I64Const 0, i64ne
        , LocalGet 2, LocalGet 1, i64xor, I64Const 0, i64ltS, i32and
        , If (BtVal I64) [LocalGet 1] [I64Const 0]
        , i64add ]
    , -- 7: con_tag
      fn tE_I [] (forced <> con <> [StructGet tCon 0])
        , -- 8: con_field
          fn tEI_E [] (forced <> con <> [StructGet tCon 1, LocalGet 1, ArrayGet tArr, ReturnCall fForce])
        , -- 9: con_len
          fn tE_I [] (forced <> con <> [StructGet tCon 1, ArrayLen])
        , -- 10: con_new
          fn tII_E [] [LocalGet 0, LocalGet 1, ArrayNewDefault tArr, StructNew tCon]
        , -- 11: con_set
          fn tEIE_V [] ([LocalGet 0] <> con <> [StructGet tCon 1, LocalGet 1, LocalGet 2, ArraySet tArr])
        , -- 12: int_val
          fn tE_L [] (forced <> unboxInt)
        , -- 13: int_new
          fn tL_E [] [LocalGet 0, StructNew tInt]
        , -- 14: str_len
          fn tE_I [] (forced <> [castTo tBytes, ArrayLen])
        , -- 15: str_at
          fn tEI_I [] (forced <> [castTo tBytes, LocalGet 1, ArrayGetU tBytes])
        , -- 16: str_new
          fn tI_E [] [LocalGet 0, ArrayNewDefault tBytes]
        , -- 17: str_set
          fn tEII_V [] [LocalGet 0, castTo tBytes, LocalGet 1, LocalGet 2, ArraySet tBytes]
        , -- 18: kind
          fn tE_I []
            [ LocalGet 0, Call fForce, LocalTee 0, RefTest False (HIdx tInt)
            , If (BtVal I32) [I32Const 0]
                [ LocalGet 0, RefTest False (HIdx tBytes)
                , If (BtVal I32) [I32Const 1]
                    [ LocalGet 0, RefTest False (HIdx tCon)
                    , If (BtVal I32) [I32Const 2] [I32Const 3] ] ] ]
        , -- 19: last_error
          fn t0_E [] [GlobalGet gErr]
    , -- 20: force, the value of something that may be a thunk
      fn tE_E []
        [ LocalGet 0, RefTest False (HIdx tThunk)
        , If BtEmpty [LocalGet 0, castTo tThunk, ReturnCall fRunThunk] []
        , LocalGet 0 ]
    , -- 21: run_thunk. While the code runs, the payload is null: that marks the
      -- thunk as running (needing it again means it depends on itself), and
      -- lets what its environment refers to be collected.
      fn tT_E [RefNull (HIdx tThunkFn), eqr]
        [ LocalGet 0, StructGet tThunk 0, LocalTee 1, RefIsNull
        , If BtEmpty [LocalGet 0, StructGet tThunk 1, Return] []
        , LocalGet 0, StructGet tThunk 1, LocalTee 2, RefIsNull
        , If BtEmpty (loopMsg <> [GlobalSet gErr, Unreachable]) []
        , LocalGet 0, RefNullI HEq, StructSet tThunk 1
        , LocalGet 2, castTo tArr, RefNullI HEq, LocalSet 2, LocalGet 1, CallRef tThunkFn
        , LocalSet 2
        , LocalGet 0, LocalGet 2, StructSet tThunk 1
        , LocalGet 0, RefNullI (HIdx tThunkFn), StructSet tThunk 0
        , LocalGet 2 ]
    , -- 22: host_apply: the host may pass a function that isn't evaluated
      fn tEE_E [] (forced <> [LocalGet 1, ReturnCall fApply])
    , -- 23: peek, the value of a thunk that has been evaluated; anything else
      -- (including a thunk that hasn't) is returned as it is
      fn tE_E []
        [ LocalGet 0, RefTest False (HIdx tThunk)
        , If BtEmpty
            [ LocalGet 0, castTo tThunk, StructGet tThunk 0, RefIsNull
            , If BtEmpty [LocalGet 0, castTo tThunk, StructGet tThunk 1, Return] [] ] []
        , LocalGet 0 ]
    ]

-- | The number of the boundary between a compiled program and the host: the operations and
-- the form of their requests, the order of the constructors that the host reads (@Eff@,
-- @Wire@, @Resolver@) and what a module exports. A stored version of a program with another
-- number is compiled again before it runs. Increase it, along with @BOUNDARY@ in
-- @host/boundary.mjs@, when a change means that older modules no longer work.
--
-- Modules without a number are older than this.
hostBoundary :: Int
hostBoundary = 1

-- | The exported runtime functions, by function index.
runtimeExports :: [Export]
runtimeExports =
  [ Export "apply" ExFunc fHostApply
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

-- | Generate an expression that evaluates to weak head normal form and leaves
-- its value on the stack, or (in tail position) returns it. The value is
-- never a thunk.
gen :: Bool -> Core -> G [Instr]
gen tl = \case
  CLocal v -> do
    w    <- localOf v
    done <- isEvaluated w
    if | done      -> pure [LocalGet w]
       | tl        -> pure [LocalGet w, ReturnCall fForce]
       | otherwise -> do
           code <- forceLocal w
           pure (code <> [LocalGet w])
  CGlobal n -> do
    g    <- globalOf n
    isFn <- gets (Set.member n . sLambdas)
    pure $ if | isFn      -> [GlobalGet g]
              | tl        -> [GlobalGet g, ReturnCall fForce]
              | otherwise -> [GlobalGet g, Call fForce]
  CInt n -> pure [I64Const n, StructNew tInt]
  CStr b -> strLit b
  CApp f args -> do
    sigs  <- gets sSigs
    f'    <- gen False f
    steps <- for (zip3 [1 :: Int ..] args (argDemands sigs f (length args))) $ \(k, a, strict) -> do
      a' <- if strict then gen False a else delay a
      pure (a' <> [if tl && k == length args then ReturnCall fApply else Call fApply])
    pure (f' <> concat steps)
  CLam ps b -> lambda ps b
  CLet v (CLocal u) b -> do
    w <- localOf u
    alias v w
    gen tl b
  CLet v r b -> do
    sigs <- gets sSigs
    d    <- failDemand
    now  <- if demands v (demand sigs d b) then pure True else isValue r
    r'   <- if now then gen False r else delay r
    w    <- bindLocal v
    when now $ markEvaluated w
    b'   <- gen tl b
    pure (r' <> [LocalSet w] <> b')
  CLetRec bs body -> do
    ws <- for bs $ \(v, r) -> do
      w <- bindLocal v
      when (isLam r) $ markEvaluated w
      pure w
    mk <- for (zip ws bs) $ \(w, (_, r)) -> do
      let fvs = Set.toList (freeLocals r)
      k <- if isLam r then liftLambda r fvs else liftThunk r fvs
      pure ( [ RefFunc k, I32Const (fromIntegral (length fvs)), ArrayNewDefault tArr
             , StructNew (if isLam r then tClo else tThunk), LocalSet w ]
           , (w, envOf (isLam r), fvs) )
    fills <- fmap concat . for mk $ \(_, (w, env, fvs)) ->
      fmap concat . for (zip [0 :: Int ..] fvs) $ \(j, fv) -> do
        src <- localOf fv
        pure ([LocalGet w] <> env <> [I32Const (fromIntegral j), LocalGet src, ArraySet tArr])
    body' <- gen tl body
    pure (concatMap fst mk <> fills <> body')
  CCon tag fs -> do
    fs' <- traverse delay fs
    pure ([I32Const (fromIntegral tag)] <> concat fs'
          <> [ArrayNewFixed tArr (length fs), StructNew tCon])
  CPrim PSeq [a, b] -> do
    a' <- gen False a
    b' <- gen tl b
    pure (a' <> [Drop] <> b')
  CPrim p args -> prim p args
  CIf c t e -> do
    c' <- cond c
    t' <- scoped (nested 1 (gen tl t))
    e' <- scoped (nested 1 (gen tl e))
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
    sigs  <- gets sSigs
    outer <- failDemand
    saved <- gets (fcFails . sFn)
    depth <- gets (fcDepth . sFn)
    modifyFn (\c -> c { fcFails = Fail (depth + 2) (demand sigs outer b) Nothing : saved })
    (a', reached) <- scoped $ do
      code  <- nested 2 (gen tl a)
      fails <- gets (fcFails . sFn)
      pure (code, headMay fails >>= flEvaluated)
    modifyFn (\c -> c { fcFails = saved })
    b' <- scoped $ do
      for_ reached $ \ws -> modifyFn (\c -> c { fcEvaluated = ws })
      nested 1 (gen tl b)
    pure [Block (BtVal eqr) ([Block BtEmpty (a' <> [Br 1])] <> b')]
  CFail -> (\d -> [Br d]) <$> failDepth
  CError msg -> do
    m <- strLit (encodeUtf8 msg)
    pure (m <> [GlobalSet gErr, Unreachable])
  where
    envOf isFn
      | isFn      = [castTo tClo, StructGet tClo 1]
      | otherwise = [castTo tThunk, StructGet tThunk 1, castTo tArr]

isLam :: Core -> Bool
isLam = \case
  CLam _ _ -> True
  _        -> False

-- | Generate an expression whose value may not be needed: a thunk, unless
-- evaluating it now is no more work than building one and cannot go wrong.
delay :: Core -> G [Instr]
delay c = isValue c >>= \case
  True  -> gen False c
  False -> case c of
    CLocal v  -> (\w -> [LocalGet w]) <$> localOf v
    CGlobal n -> (\g -> [GlobalGet g]) <$> globalOf n
    _ | isArith c -> speculate
      | otherwise -> thunk
  where
    thunk = do
      let fvs = Set.toList (freeLocals c)
      k <- liftThunk c fvs
      capture k fvs tThunk
    -- Arithmetic is done now if its operands turn out to be evaluated when we
    -- get here. Otherwise a counter that is passed along but not demanded, as
    -- in @from n = n :: from (n + 1)@, grows a chain of thunks.
    speculate = do
      ws      <- ordNub <$> traverse localOf (Set.toList (freeLocals c))
      pending <- filterM (fmap not . isEvaluated) ws
      now     <- scoped (traverse_ markEvaluated pending *> gen False c)
      later   <- thunk
      let ready w = [LocalGet w, Call fPeek, LocalTee w, RefTest False (HIdx tInt)]
      pure (concatMap ready pending <> replicate (length pending - 1) i32and
            <> [If (BtVal eqr) now later])

-- | Whether an expression is already a value, or total arithmetic on
-- values. Division, string indexing and comparison are left out: they can
-- fail, or evaluate something that does.
isValue :: Core -> G Bool
isValue = \case
  CLocal v   -> localOf v >>= isEvaluated
  CGlobal n  -> gets (Set.member n . sLambdas)
  CInt _     -> pure True
  CStr _     -> pure True
  CLam _ _   -> pure True
  CCon _ _   -> pure True
  c@(CPrim _ as)
    | isArith c -> and <$> traverse isValue as
  _          -> pure False

-- | Whether an expression is nothing but arithmetic that cannot fail, on
-- variables and literals.
isArith :: Core -> Bool
isArith = \case
  CPrim p as -> p `elem` [PAdd, PSub, PMul, PNeg, PBitAnd, PBitOr, PShl, PShr]
                  && all operand as
  _          -> False
  where
    operand = \case
      CLocal _ -> True
      CInt _   -> True
      c        -> isArith c

globalOf :: Text -> G Int
globalOf n = gets (Map.lookup n . sGlobals) >>= \case
  Just i  -> pure i
  Nothing -> panic ("Primordial.Codegen.Wasm: unknown global " <> n)

-- | Evaluate the value in a wasm local in place, unless it is known to be
-- evaluated already.
forceLocal :: Int -> G [Instr]
forceLocal w = isEvaluated w >>= \case
  True  -> pure []
  False -> do
    markEvaluated w
    pure [LocalGet w, Call fForce, LocalSet w]

isEvaluated :: Int -> G Bool
isEvaluated w = gets (Set.member w . fcEvaluated . sFn)

markEvaluated :: Int -> G ()
markEvaluated w = modifyFn (\c -> c { fcEvaluated = Set.insert w (fcEvaluated c) })

-- | Run a generator for code that may not execute: what it evaluates is not
-- known to be evaluated afterwards.
scoped :: G a -> G a
scoped g = do
  saved <- gets (fcEvaluated . sFn)
  r <- g
  modifyFn (\c -> c { fcEvaluated = saved })
  pure r

-- | The demand of what runs if the current expression fails.
failDemand :: G Demand
failDemand = gets (maybe noDemand flDemand . headMay . fcFails . sFn)

-- | The label to branch to on failure. The locals evaluated by now are
-- remembered, since they still are if control ends up there.
failDepth :: G Int
failDepth = do
  c <- gets sFn
  case fcFails c of
    fl : rest -> do
      let now = fcEvaluated c
          fl' = fl { flEvaluated = Just (maybe now (Set.intersection now) (flEvaluated fl)) }
      modifyFn (\ctx -> ctx { fcFails = fl' : rest })
      pure (fcDepth c - flLevel fl)
    []        -> panic "Primordial.Codegen.Wasm: failure outside an alternative"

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
-- label on mismatch and binding variables. The value is evaluated only if the
-- pattern looks at it.
pat :: Int -> CPat -> G [Instr]
pat w = \case
  CPAny -> pure []
  CPBind v -> [] <$ alias v w
  CPAs v p -> alias v w *> pat w p
  CPInt n -> do
    f <- forceLocal w
    d <- failDepth
    pure (f <> [LocalGet w] <> unboxInt <> [I64Const n, i64ne, BrIf d])
  CPStr b -> do
    f <- forceLocal w
    d <- failDepth
    s <- strLit b
    pure (f <> [LocalGet w] <> s <> [Call fCmp, BrIf d])
  CPCon tag multi subs -> do
    f    <- forceLocal w
    test <- if multi
      then (\d -> [ LocalGet w, castTo tCon, StructGet tCon 0
                  , I32Const (fromIntegral tag), i32ne, BrIf d ]) <$> failDepth
      else pure []
    fields <- for (zip [0 :: Int ..] subs) $ \(k, sp) -> case sp of
      CPAny -> pure []
      _ -> do
        t   <- freshLocal eqr
        sub <- pat t sp
        pure ([ LocalGet w, castTo tCon, StructGet tCon 1, I32Const (fromIntegral k)
              , ArrayGet tArr, LocalSet t ] <> sub)
    pure (f <> test <> concat fields)

-- * Closures and thunks

-- | Build a closure for a lambda, capturing its free variables.
lambda :: [Int] -> Core -> G [Instr]
lambda ps b = do
  let l   = CLam ps b
      fvs = Set.toList (freeLocals l)
  k <- liftLambda l fvs
  capture k fvs tClo

-- | Allocate a closure or thunk: a code reference and the captured variables.
capture :: Int -> [Int] -> Int -> G [Instr]
capture k fvs t = do
  cap <- for fvs localOf
  pure ([RefFunc k] <> map LocalGet cap <> [ArrayNewFixed tArr (length fvs), StructNew t])

-- | Compile a lambda to a top-level function taking its environment and its
-- first argument; returns the function's index. Further parameters become
-- nested lambdas.
liftLambda :: Core -> [Int] -> G Int
liftLambda l fvs = case l of
  CLam [x] b      -> liftCode tFn 2 [(x, 1)] fvs b
  CLam (x : xs) b -> liftCode tFn 2 [(x, 1)] fvs (CLam xs b)
  _               -> panic "Primordial.Codegen.Wasm: liftLambda of a non-lambda"

-- | Compile a delayed expression to a function taking its environment.
liftThunk :: Core -> [Int] -> G Int
liftThunk c fvs = liftCode tThunkFn 1 [] fvs c

-- | Compile an expression to a function of its own. The environment is
-- parameter 0; variables that are evaluated where they are captured are known
-- to be evaluated inside.
liftCode :: Int -> Int -> [(Int, Int)] -> [Int] -> Core -> G Int
liftCode ty nparams params fvs body = do
  k <- gets sNextFn
  modify (\s -> s { sNextFn = k + 1 })
  known <- for fvs (localOf >=> isEvaluated)
  saved <- gets sFn
  modify (\s -> s { sFn = (newCtx nparams) { fcMap = Map.fromList params } })
  loads <- for (zip3 [0 :: Int ..] fvs known) $ \(j, fv, evaluated) -> do
    w <- bindLocal fv
    when evaluated $ markEvaluated w
    pure [LocalGet 0, I32Const (fromIntegral j), ArrayGet tArr, LocalSet w]
  code <- gen True body
  ctx  <- gets sFn
  modify (\s -> s { sFn = saved
                   , sFuncs = Map.insert k (ty, FuncBody (reverse (fcLocals ctx)) (concat loads <> code)) (sFuncs s) })
  pure k

-- * Whole programs

-- | Lower a program to a module. The requested globals, given with the name to export
-- them by, get @get_<name>@ exports, which evaluate them.
--
-- @init@ only allocates: functions become closures, and everything else a
-- thunk that runs when it is first needed, so the order doesn't matter and
-- values may refer to themselves.
lowerProgram :: [(Text, Text)] -> Program -> Either Text ByteString
lowerProgram exported (Program globals) = do
  let names   = map fst globals
      gmap    = Map.fromList (zip names [1 ..])
      st0     = S { sTypes = baseTypes, sFuncs = Map.empty, sNextFn = firstUserFn
                  , sData = [], sGlobals = gmap
                  , sLambdas = Set.fromList [ n | (n, c) <- globals, isLam c ]
                  , sSigs = signatures globals, sFn = newCtx 0 }
      ((rt, initFn, tGet), st) = runState build st0
      build = do
        library <- runtimeFuncs
        tInit <- funcType [] []
        tGetter <- funcType [] [eqr]
        initCode <- fmap concat . for globals $ \(n, c) -> do
          code <- case c of
            CLam ps b -> lambda ps b
            _         -> do k <- liftThunk c []; capture k [] tThunk
          g <- globalOf n
          pure (code <> [GlobalSet g])
        ctx <- gets sFn
        pure (library, (tInit, FuncBody (reverse (fcLocals ctx)) initCode), tGetter)
      userFns   = Map.toAscList (sFuncs st)
      initIdx   = firstUserFn + length userFns
      getters   = [ (tGet, FuncBody [] [GlobalGet g, ReturnCall fForce])
                  | (_, n) <- exported, Just g <- [Map.lookup n gmap] ]
      getterIdx = zip [initIdx + 1 ..] [ e | (e, n) <- exported, Map.member n gmap ]
      funcs     = rt <> map snd userFns <> [initFn] <> getters
      exports   = runtimeExports
        <> [Export "init" ExFunc initIdx]
        <> [ Export ("get_" <> n) ExFunc i | (i, n) <- getterIdx ]
      globalsW  = Global eqr Mutable [RefNullI HEq] : [ Global eqr Mutable [RefNullI HEq] | _ <- names ]
  when (length rt /= firstUserFn) $
    Left "internal error: the runtime library doesn't match its function indices"
  when (map fst userFns /= [firstUserFn .. firstUserFn + length userFns - 1]) $
    Left "internal error: function indices are not contiguous"
  pure . encodeModule $ WasmModule
    { wmTypes   = sTypes st
    , wmFuncs   = funcs
    , wmGlobals = globalsW
    , wmExports = exports
    , wmData    = map DataSeg (reverse (sData st))
    , wmCustom  = [("primordial.boundary", show hostBoundary)]
    }
