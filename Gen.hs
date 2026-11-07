-- | LLVM backend for the COOL compiler.
--
-- Object model (uniform heap objects):
--   * every COOL value is a heap object: [i64 tag, i64 size, ptr dispatchTable, payload...]
--   * Int   : payload i32 value                at offset 24
--   * Bool  : payload i8 (0/1)                 at offset 24
--   * String: payload [i32 length, ptr data]   at offsets 24 / 32
--   * class instance: attributes are 'ptr'-sized slots at offset 24 + 8 * slot
--
-- Dispatch: vtable per class (@.disp.<Class>), parent slots extended by own
-- methods (overrides keep their inherited slot).
module Gen
    ( Value(..)
    , CodeGen
    , CodeGenEnv(..)
    , CodeGenState(..)
    , generateIR
    , buildCodeGenEnv
    , emitBody
    , emitGlobal
    , freshReg
    , freshLabel
    , freshLocal
    , setFunction
    , internStr
    , parentOf
    , lookupMethod
    , methodOwner
    , methodSlot
    , attrSlot
    , classTag
    , objectSizeOf
    , methodSym
    , initSym
    , dispSym
    , skelSym
    ) where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as B

import Data.Char (ord)
import Data.List (foldl')
import Data.Maybe (fromMaybe)

import Control.Monad (forM_, join)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import Control.Monad.State (StateT, State, runState, get, gets, modify', put)

import AST (Class (..), Feature (..), Expr (..), Formal (..))
import Semantic (ClassEnv, MethodEnv, AttrEnv, MethodSig (..), TypeInfo, findMethodWithOwner)

type ClassName = String
type IDName = String

-- | An LLVM value: result register plus its type.
data Value = Value
    { valTy  :: String  -- ^ LLVM type, e.g. @"ptr"@, @"i32"@, @"i8"@, @"i1"@
    , valReg :: String  -- ^ register/global operand, e.g. @"%tmp.3"@, @"8"@
    } deriving (Eq, Show)

-- | Object layout offsets (bytes). Header is [i64 tag, i64 size, ptr dispatch].
tagOff, sizeOff, dispatchOff, headerSize :: Int
tagOff = 0
sizeOff = 8
dispatchOff = 16
headerSize = 24

intPayloadOff, stringLenOff, stringDataOff :: Int
intPayloadOff = 24
stringLenOff = 24
stringDataOff = 32

attrOffset :: Int -> Int
attrOffset k = headerSize + 8 * k

-- | Reader environment: everything codegen needs, computed once from the
-- typed AST and the semantic environments.
data CodeGenEnv = CodeGenEnv
    { classEnv    :: ClassEnv                          -- class -> parent
    , methodEnv   :: MethodEnv                         -- class -> method -> sig
    , attrEnv     :: AttrEnv                           -- class -> attr -> type
    , classAsts   :: Map ClassName [Feature TypeInfo]  -- features in declaration order
    , classOrder  :: [ClassName]                       -- base classes + declaration order
    , classTags   :: Map ClassName Int                 -- DFS preorder tags
    , methodSlots :: Map ClassName (Map IDName Int)    -- method name -> vtable slot
    , methodTable :: Map ClassName (Map Int IDName)    -- vtable slot -> method name
    , attrSlots   :: Map ClassName (Map IDName Int)    -- attr name -> object slot
    , objectSizes :: Map ClassName Int                 -- malloc size in bytes
    , locals      :: Map IDName Value                  -- var -> (alloca, type)
    , currentCls  :: ClassName                         -- context class for SELF_TYPE
    }

-- | Emission state: counters, the two IR sections and string interning.
data CodeGenState = CodeGenState
    { regCount        :: Int
    , labelCount      :: Int
    , strCount        :: Int
    , irBuffer        :: [B.Builder]           -- function bodies, reverse order
    , globalBuffer    :: [B.Builder]           -- types, globals, runtime, reverse order
    , stringConsts    :: Map String String     -- literal content -> global symbol
    , currentFunction :: String
    }

type CodeGen a = ReaderT CodeGenEnv (State CodeGenState) a

--------------------------------------------------------------------------------
-- Environment construction
--------------------------------------------------------------------------------

-- | Canonical base classes; tags are assigned to these first.
baseClassOrder :: [ClassName]
baseClassOrder = ["Object", "IO", "Int", "String", "Bool"]

-- | Method declaration order of base classes (= vtable slot order).
baseMethodOrder :: ClassName -> [IDName]
baseMethodOrder "Object" = ["abort", "type_name", "copy"]
baseMethodOrder "IO"     = ["out_string", "out_int", "in_string", "in_int"]
baseMethodOrder "String" = ["length", "concat", "substr"]
baseMethodOrder _        = []

-- | Malloc size for builtin classes; user classes derived from attr count.
baseSizeOf :: ClassName -> Maybe Int
baseSizeOf "Object" = Just headerSize
baseSizeOf "IO"     = Just headerSize
baseSizeOf "Int"    = Just 32     -- header + i32 payload
baseSizeOf "String" = Just 40     -- header + i32 len + ptr data
baseSizeOf "Bool"   = Just 32     -- header + i8 payload
baseSizeOf _        = Nothing

-- | Parent class as recorded in the class environment. The root @Object@ maps
-- to @\"\"@; everywhere else the answer defaults to @Object@.
parentClass :: ClassEnv -> ClassName -> ClassName
parentClass cEnv c = fromMaybe "Object" (Map.lookup c cEnv)

-- | Tags assigned by DFS preorder from @Object@, using declaration order to
-- break ties. Returns the tag map plus the DFS order (parents first).
assignTags :: ClassEnv -> [ClassName] -> (Map ClassName Int, [ClassName])
assignTags cEnv order =
    let children c = filter (\x -> parentClass cEnv x == c) order
        walk _ [] = []
        walk n (c : cs) = (c, n) : walk (n + 1) (children c ++ cs)
        preorder = walk 0 ["Object"]
    in (Map.fromList preorder, map fst preorder)

-- | Methods declared in a class, in source order. Base classes use the
-- canonical builtin order; user classes use their feature list.
declaredMethodsOf :: Map ClassName [Feature TypeInfo] -> ClassName -> [IDName]
declaredMethodsOf classAsts cls =
    case Map.lookup cls classAsts of
        Just features -> [m | Method _ m _ _ _ <- features]
        Nothing       -> baseMethodOrder cls

-- | Attributes declared in a class: (name, declared type), source order.
declaredAttrsOf :: Map ClassName [Feature TypeInfo] -> ClassName -> [(IDName, String)]
declaredAttrsOf classAsts cls =
    [ (n, t) | Attribute _ n t _ <- Map.findWithDefault [] cls classAsts ]

-- | Vtable/attr slot maps and object sizes, walking classes parent-first.
-- A method override keeps the parent's slot; new methods are appended after
-- the parent's table. Built from the typed AST (declaration order), never
-- from the unordered AttrEnv/MethodEnv maps.
buildTables :: ClassEnv -> Map ClassName [Feature TypeInfo] -> [ClassName]
            -> ( Map ClassName (Map IDName Int)
               , Map ClassName (Map Int IDName)
               , Map ClassName (Map IDName Int)
               , Map ClassName Int )
buildTables cEnv classAsts = foldl' step (Map.empty, Map.empty, Map.empty, Map.empty)
  where
    step (slots, tables, attrs, sizes) cls =
        let parent = parentClass cEnv cls
            parentSlots = Map.findWithDefault Map.empty parent slots
            parentAttrs = Map.findWithDefault Map.empty parent attrs
            parentTable = Map.findWithDefault Map.empty parent tables

            addMethod (sm, tm, n) name =
                case Map.lookup name parentSlots of
                    Just s  -> (sm, Map.insert s name tm, n)   -- override
                    Nothing -> (Map.insert name n sm, Map.insert n name tm, n + 1)
            (mSlots, mTable, _) =
                foldl' addMethod (parentSlots, parentTable, Map.size parentSlots)
                                 (declaredMethodsOf classAsts cls)

            addAttr (am, n) (name, _t) = (Map.insert name n am, n + 1)
            (aSlots, _) =
                foldl' addAttr (parentAttrs, Map.size parentAttrs)
                               (declaredAttrsOf classAsts cls)

            size = fromMaybe (headerSize + 8 * Map.size aSlots) (baseSizeOf cls)
        in ( Map.insert cls mSlots slots
           , Map.insert cls mTable tables
           , Map.insert cls aSlots attrs
           , Map.insert cls size sizes )

buildCodeGenEnv :: [Class TypeInfo] -> ClassEnv -> MethodEnv -> AttrEnv -> CodeGenEnv
buildCodeGenEnv ast cEnv mEnv aEnv = CodeGenEnv
    { classEnv = cEnv
    , methodEnv = mEnv
    , attrEnv = aEnv
    , classAsts = classAsts
    , classOrder = order
    , classTags = tags
    , methodSlots = slots
    , methodTable = tables
    , attrSlots = attrs
    , objectSizes = sizes
    , locals = Map.empty
    , currentCls = "Object"
    }
  where
    classAsts = Map.fromList [ (n, fs) | Class _ n _ fs <- ast ]
    declOrder = [ n | Class _ n _ _ <- ast ]
    order = baseClassOrder ++ [ n | n <- declOrder, n `notElem` baseClassOrder ]
    (tags, tagOrder) = assignTags cEnv order
    (slots, tables, attrs, sizes) = buildTables cEnv classAsts tagOrder

--------------------------------------------------------------------------------
-- Environment lookups inside CodeGen
--------------------------------------------------------------------------------

parentOf :: ClassName -> CodeGen ClassName
parentOf cls = asks (\env -> parentClass (classEnv env) cls)

-- | Method signature for @cls.name@: walk the inheritance chain (the semantic
-- class environment records only explicitly declared methods per class).
lookupMethod :: ClassName -> IDName -> CodeGen (Maybe MethodSig)
lookupMethod cls name =
    asks (\env -> snd <$> findMethodWithOwner (classEnv env) (methodEnv env) cls name)

-- | Most-derived class in @cls@'s chain that declares @name@; that class's
-- codegen output fills the corresponding vtable entry.
methodOwner :: ClassName -> IDName -> CodeGen ClassName
methodOwner cls name =
    asks (\env -> maybe "" fst (findMethodWithOwner (classEnv env) (methodEnv env) cls name))

methodSlot :: ClassName -> IDName -> CodeGen (Maybe Int)
methodSlot cls name =
    asks (\env -> Map.lookup name (Map.findWithDefault Map.empty cls (methodSlots env)))

attrSlot :: ClassName -> IDName -> CodeGen (Maybe Int)
attrSlot cls name =
    asks (\env -> Map.lookup name (Map.findWithDefault Map.empty cls (attrSlots env)))

classTag :: ClassName -> CodeGen (Maybe Int)
classTag cls = asks (Map.lookup cls . classTags)

objectSizeOf :: ClassName -> CodeGen (Maybe Int)
objectSizeOf cls = asks (Map.lookup cls . objectSizes)

--------------------------------------------------------------------------------
-- Naming / symbols
--------------------------------------------------------------------------------

methodSym :: ClassName -> IDName -> String
methodSym cls m = "@" ++ cls ++ "." ++ m

initSym :: ClassName -> String
initSym cls = "@" ++ cls ++ ".init"

dispSym :: ClassName -> String
dispSym cls = "@.disp." ++ cls

skelSym :: ClassName -> String
skelSym cls = "@.skel." ++ cls

--------------------------------------------------------------------------------
-- Monad plumbing
--------------------------------------------------------------------------------

initialState :: CodeGenState
initialState = CodeGenState
    { regCount = 0
    , labelCount = 0
    , strCount = 0
    , irBuffer = []
    , globalBuffer = []
    , stringConsts = Map.empty
    , currentFunction = ""
    }

runCodeGen :: CodeGenEnv -> CodeGen a -> (a, CodeGenState)
runCodeGen env act = runState (runReaderT act env) initialState

-- | Append a line to the function-body section. A trailing newline is added
-- automatically; full blocks should be composed without one.
emitBody :: B.Builder -> CodeGen ()
emitBody b = modify' (\st -> st { irBuffer = (b <> line "\n") : irBuffer st })

-- | Append a line to the module-level section (types, globals, runtime).
emitGlobal :: B.Builder -> CodeGen ()
emitGlobal b = modify' (\st -> st { globalBuffer = (b <> line "\n") : globalBuffer st })

freshReg :: IDName -> CodeGen String
freshReg hint = do
    n <- gets regCount
    modify' (\st -> st { regCount = n + 1 })
    pure ("%" ++ hint ++ "." ++ show n)

freshLabel :: IDName -> CodeGen String
freshLabel prefix = do
    n <- gets labelCount
    modify' (\st -> st { labelCount = n + 1 })
    pure (prefix ++ "." ++ show n)

freshLocal :: IDName -> CodeGen String
freshLocal hint = freshReg (hint ++ ".addr")

setFunction :: IDName -> CodeGen ()
setFunction name = modify' (\st -> st { currentFunction = name })

line :: String -> B.Builder
line = B.fromString

-- | LLVM-escape a literal: printable ASCII is emitted as-is (except quote and
-- backslash), everything else as @\\XX@ hex.
escapeStr :: String -> String
escapeStr = concatMap esc
  where
    esc ch
        | ch >= ' ' && ch <= '~' && ch /= '"' && ch /= '\\' = [ch]
        | otherwise =
            let v = ord ch
                hexd d | d < 10    = toEnum (ord '0' + d)
                       | otherwise = toEnum (ord 'A' + (d - 10))
            in "\\" ++ [hexd (v `div` 16), hexd (v `mod` 16)]

-- | Intern a string literal, emitting its data bytes once; returns the
-- global data symbol. The object box itself is materialized separately.
internStr :: IDName -> CodeGen IDName
internStr s = do
    st <- get
    case Map.lookup s (stringConsts st) of
        Just sym -> pure sym
        Nothing -> do
            let n = strCount st
                sym = "@.str." ++ show n
                len = length s + 1          -- include NUL terminator
            emitGlobal $ line $
                sym ++ " = private constant [" ++ show len ++ " x i8] c\""
                    ++ escapeStr s ++ "\\00\", align 1"
            put st { strCount = n + 1
                   , stringConsts = Map.insert s sym (stringConsts st) }
            pure sym

--------------------------------------------------------------------------------
-- Module assembly
--------------------------------------------------------------------------------

emitPreamble :: CodeGen ()
emitPreamble = do
    forM_ preambleLines emitGlobal
  where
    preambleLines = map line
        [ "; module generated by cool-comp"
        , ""
        , "%Header = type { i64, i64, ptr }              ; [tag, size, dispatch ptr]"
        , "%StrBox = type { i64, i64, ptr, i32, ptr }   ; String object: header + [len, data ptr]"
        , ""
        , "declare ptr  @malloc(i64)"
        , "declare void @free(ptr)"
        , "declare i32  @printf(ptr, ...)"
        , "declare i32  @scanf(ptr, ...)"
        , "declare i32  @strcmp(ptr, ptr)"
        , "declare i64  @strlen(ptr)"
        , "declare void @exit(i32)"
        , "declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)"
        , ""
        ]

-- Placeholder entry point; replaced once program codegen is wired in.
emitPlaceholderMain :: CodeGen ()
emitPlaceholderMain = emitBody $ line $ foldr1 (\a b -> a ++ "\n" ++ b)
    [ "; placeholder program entry - real definition comes with program codegen"
    , "define i32 @main() {"
    , "entry:"
    , "  ret i32 0"
    , "}"
    ]

assembleIR :: CodeGenState -> TL.Text
assembleIR st = B.toLazyText $ mconcat $
    reverse (globalBuffer st) ++ [line "\n"] ++ reverse (irBuffer st)

-- | Backend entry point: typed AST + semantic envs -> LLVM IR text.
generateIR :: [Class TypeInfo] -> ClassEnv -> MethodEnv -> AttrEnv -> TL.Text
generateIR ast cEnv mEnv aEnv =
    let env0 = buildCodeGenEnv ast cEnv mEnv aEnv
        (_, st) = runCodeGen env0 program
    in assembleIR st
  where
    program = do
        emitPreamble
        emitPlaceholderMain
        -- per-class runtime, skeletons, dispatch tables, method bodies:
        -- later steps
