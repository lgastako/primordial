{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A small binary encoder for WebAssembly modules, with the WasmGC type
-- constructs and the instructions the code generator needs.
--
-- It is deliberately low-level and total: it builds bytes from a structured
-- description and does no validation (the engine does that).
module Primordial.Wasm.Encode
  ( -- * Types
    FieldType(..)
  , HeapType(..)
  , Mut(..)
  , TypeDef(..)
  , ValType(..)
    -- * Modules
  , DataSeg(..)
  , Export(..)
  , ExportKind(..)
  , FuncBody(..)
  , Global(..)
  , WasmModule(..)
  , emptyModule
  , encodeModule
    -- * Instructions
  , BlockType(..)
  , Instr(..)
    -- * Primitives, exposed for tests
  , sleb
  , uleb
  ) where

import Primordial.Prelude


import qualified Data.ByteString         as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy    as LBS

-- * Types

data HeapType
  = HAny
  | HEq
  | HFunc
  | HI31
  | HStruct
  | HArray
  | HNone
  | HIdx !Int   -- ^ a type defined in the module
  deriving (Eq, Show)

data ValType
  = I32
  | I64
  | Ref !HeapType      -- ^ @(ref ht)@, non-nullable
  | RefNull !HeapType  -- ^ @(ref null ht)@
  deriving (Eq, Show)

data Mut = Immutable | Mutable
  deriving (Eq, Show)

data FieldType
  = FVal !ValType !Mut
  | FI8 !Mut
  deriving (Eq, Show)

data TypeDef
  = TFunc [ValType] [ValType]
  | TStruct [FieldType]
  | TArray FieldType
  deriving (Eq, Show)

-- * Instructions

data BlockType
  = BtEmpty
  | BtVal ValType
  | BtIdx Int
  deriving (Eq, Show)

data Instr
  = Unreachable
  | Nop
  | Block BlockType [Instr]
  | Loop BlockType [Instr]
  | If BlockType [Instr] [Instr]
  | Br Int
  | BrIf Int
  | Return
  | Call Int
  | ReturnCall Int
  | CallRef Int
  | ReturnCallRef Int
  | Drop
  | LocalGet Int
  | LocalSet Int
  | LocalTee Int
  | GlobalGet Int
  | GlobalSet Int
  | I32Const Int32
  | I64Const Int64
  | I32Op Word8           -- ^ a plain numeric opcode (comparison, arithmetic)
  | I64Op Word8
  | RefNullI HeapType
  | RefIsNull
  | RefFunc Int
  | RefEq
  | RefAsNonNull
  | RefI31
  | I31GetU
  | RefTest Bool HeapType   -- ^ nullable?, target
  | RefCast Bool HeapType
  | StructNew Int
  | StructGet Int Int
  | StructSet Int Int
  | ArrayNew Int
  | ArrayNewDefault Int
  | ArrayNewFixed Int Int
  | ArrayNewData Int Int
  | ArrayGet Int
  | ArrayGetU Int
  | ArraySet Int
  | ArrayLen
  | ArrayCopy Int Int
  deriving (Eq, Show)

-- * Modules

data Global = Global
  { gType :: ValType
  , gMut  :: Mut
  , gInit :: [Instr]
  } deriving (Eq, Show)

data ExportKind = ExFunc | ExGlobal
  deriving (Eq, Show)

data Export = Export
  { exName :: Text
  , exKind :: ExportKind
  , exIdx  :: Int
  } deriving (Eq, Show)

data FuncBody = FuncBody
  { fbLocals :: [ValType]   -- ^ locals after the parameters
  , fbCode   :: [Instr]
  } deriving (Eq, Show)

newtype DataSeg = DataSeg ByteString
  deriving (Eq, Show)

-- | A module with no imports. Types are each their own recursive group.
data WasmModule = WasmModule
  { wmTypes   :: [TypeDef]
  , wmFuncs   :: [(Int, FuncBody)]   -- ^ type index and body, in index order
  , wmGlobals :: [Global]
  , wmExports :: [Export]
  , wmData    :: [DataSeg]           -- ^ passive data segments
  , wmCustom  :: [(Text, ByteString)]  -- ^ custom sections: a name, and bytes for whoever reads it
  } deriving (Eq, Show)

emptyModule :: WasmModule
emptyModule = WasmModule [] [] [] [] [] []

-- * Encoding

uleb :: Word64 -> BB.Builder
uleb n
  | n < 0x80  = BB.word8 (fromIntegral n)
  | otherwise = BB.word8 (fromIntegral (n .&. 0x7f) .|. 0x80) <> uleb (n `shiftR` 7)

sleb :: Int64 -> BB.Builder
sleb n
  | done      = BB.word8 byte
  | otherwise = BB.word8 (byte .|. 0x80) <> sleb rest
  where
    byte = fromIntegral (n .&. 0x7f) :: Word8
    rest = n `shiftR` 7
    done = (rest == 0 && not (testBit byte 6)) || (rest == -1 && testBit byte 6)

int :: Int -> BB.Builder
int = uleb . fromIntegral

vec :: [BB.Builder] -> BB.Builder
vec xs = int (length xs) <> mconcat xs

bytes :: ByteString -> BB.Builder
bytes b = int (BS.length b) <> BB.byteString b

name :: Text -> BB.Builder
name = bytes . encodeUtf8

heapType :: HeapType -> BB.Builder
heapType = \case
  HAny    -> BB.word8 0x6E
  HEq     -> BB.word8 0x6D
  HFunc   -> BB.word8 0x70
  HI31    -> BB.word8 0x6C
  HStruct -> BB.word8 0x6B
  HArray  -> BB.word8 0x6A
  HNone   -> BB.word8 0x71
  HIdx i  -> sleb (fromIntegral i)

valType :: ValType -> BB.Builder
valType = \case
  I32        -> BB.word8 0x7F
  I64        -> BB.word8 0x7E
  Ref h      -> BB.word8 0x64 <> heapType h
  RefNull h  -> case h of
    HIdx _ -> BB.word8 0x63 <> heapType h
    _      -> heapType h  -- the one-byte abbreviation, e.g. eqref

mut :: Mut -> BB.Builder
mut = BB.word8 . \case Immutable -> 0; Mutable -> 1

fieldType :: FieldType -> BB.Builder
fieldType = \case
  FVal t m -> valType t <> mut m
  FI8 m    -> BB.word8 0x78 <> mut m

typeDef :: TypeDef -> BB.Builder
typeDef = \case
  TFunc ps rs -> BB.word8 0x60 <> vec (map valType ps) <> vec (map valType rs)
  TStruct fs  -> BB.word8 0x5F <> vec (map fieldType fs)
  TArray f    -> BB.word8 0x5E <> fieldType f

blockType :: BlockType -> BB.Builder
blockType = \case
  BtEmpty -> BB.word8 0x40
  BtVal t -> valType t
  BtIdx i -> sleb (fromIntegral i)

gc :: Word8 -> BB.Builder
gc op = BB.word8 0xFB <> BB.word8 op

instrs :: [Instr] -> BB.Builder
instrs = foldMap instr

instr :: Instr -> BB.Builder
instr = \case
  Unreachable        -> BB.word8 0x00
  Nop                -> BB.word8 0x01
  Block bt is        -> BB.word8 0x02 <> blockType bt <> instrs is <> BB.word8 0x0B
  Loop bt is         -> BB.word8 0x03 <> blockType bt <> instrs is <> BB.word8 0x0B
  If bt t e
    | null e         -> BB.word8 0x04 <> blockType bt <> instrs t <> BB.word8 0x0B
    | otherwise      -> BB.word8 0x04 <> blockType bt <> instrs t
                          <> BB.word8 0x05 <> instrs e <> BB.word8 0x0B
  Br i               -> BB.word8 0x0C <> int i
  BrIf i             -> BB.word8 0x0D <> int i
  Return             -> BB.word8 0x0F
  Call i             -> BB.word8 0x10 <> int i
  ReturnCall i       -> BB.word8 0x12 <> int i
  CallRef t          -> BB.word8 0x14 <> int t
  ReturnCallRef t    -> BB.word8 0x15 <> int t
  Drop               -> BB.word8 0x1A
  LocalGet i         -> BB.word8 0x20 <> int i
  LocalSet i         -> BB.word8 0x21 <> int i
  LocalTee i         -> BB.word8 0x22 <> int i
  GlobalGet i        -> BB.word8 0x23 <> int i
  GlobalSet i        -> BB.word8 0x24 <> int i
  I32Const n         -> BB.word8 0x41 <> sleb (fromIntegral n)
  I64Const n         -> BB.word8 0x42 <> sleb n
  I32Op o            -> BB.word8 o
  I64Op o            -> BB.word8 o
  RefNullI h         -> BB.word8 0xD0 <> heapType h
  RefIsNull          -> BB.word8 0xD1
  RefFunc i          -> BB.word8 0xD2 <> int i
  RefEq              -> BB.word8 0xD3
  RefAsNonNull       -> BB.word8 0xD4
  RefI31             -> gc 0x1C
  I31GetU            -> gc 0x1E
  RefTest n h        -> gc (if n then 0x15 else 0x14) <> heapType h
  RefCast n h        -> gc (if n then 0x17 else 0x16) <> heapType h
  StructNew t        -> gc 0x00 <> int t
  StructGet t f      -> gc 0x02 <> int t <> int f
  StructSet t f      -> gc 0x05 <> int t <> int f
  ArrayNew t         -> gc 0x06 <> int t
  ArrayNewDefault t  -> gc 0x07 <> int t
  ArrayNewFixed t n  -> gc 0x08 <> int t <> int n
  ArrayNewData t d   -> gc 0x09 <> int t <> int d
  ArrayGet t         -> gc 0x0B <> int t
  ArrayGetU t        -> gc 0x0D <> int t
  ArraySet t         -> gc 0x0E <> int t
  ArrayLen           -> gc 0x0F
  ArrayCopy d s      -> gc 0x11 <> int d <> int s

section :: Word8 -> BB.Builder -> BB.Builder
section sid body = BB.word8 sid <> int (fromIntegral (LBS.length b)) <> BB.lazyByteString b
  where
    b = BB.toLazyByteString body

-- | Locals are run-length encoded: consecutive locals of one type share an
-- entry.
localsVec :: [ValType] -> BB.Builder
localsVec ts = vec [ int (length g) <> valType (headOr g) | g <- groups ts ]
  where
    groups = foldr step []
    step t ((u : us) : rest) | t == u = (t : u : us) : rest
    step t rest                       = [t] : rest
    headOr = \case (t : _) -> t; [] -> I32

funcBody :: FuncBody -> BB.Builder
funcBody (FuncBody ls code) = int (fromIntegral (LBS.length b)) <> BB.lazyByteString b
  where
    b = BB.toLazyByteString (localsVec ls <> instrs code <> BB.word8 0x0B)

global :: Global -> BB.Builder
global (Global t m i) = valType t <> mut m <> instrs i <> BB.word8 0x0B

export :: Export -> BB.Builder
export (Export n k i) = name n <> BB.word8 (case k of ExFunc -> 0; ExGlobal -> 3) <> int i

encodeModule :: WasmModule -> ByteString
encodeModule m = LBS.toStrict . BB.toLazyByteString $ mconcat
  [ BB.byteString "\0asm\1\0\0\0"
  , foldMap (\(n, d) -> section 0 (name n <> BB.byteString d)) (wmCustom m)
  , section 1  (vec (map typeDef (wmTypes m)))
  , section 3  (vec [ int t | (t, _) <- wmFuncs m ])
  , section 6  (vec (map global (wmGlobals m)))
  , section 7  (vec (map export (wmExports m)))
    -- A declarative element segment lets 'RefFunc' name every function.
  , section 9  (vec [ BB.word8 0x03 <> BB.word8 0x00
                        <> vec [ int i | i <- [0 .. length (wmFuncs m) - 1] ] ])
  , section 12 (int (length (wmData m)))
  , section 10 (vec (map (funcBody . snd) (wmFuncs m)))
  , section 11 (vec [ BB.word8 0x01 <> bytes d | DataSeg d <- wmData m ])
  ]
