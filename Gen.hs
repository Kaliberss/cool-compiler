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
    , LocalLoc(..)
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
import Data.List (foldl', intercalate, sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)

import Control.Monad (forM, forM_, join, unless)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import Control.Monad.State (StateT, State, runState, get, gets, modify', put)

import AST (Class (..), Feature (..), Expr (..), Formal (..), LetBinding (..), CaseStructure (..))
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
    , classSpans  :: Map ClassName (Int, Int)          -- case tag interval [lo, hi]
    , locals      :: Map IDName LocalLoc               -- variable binding slots
    , currentCls  :: ClassName                         -- context class for SELF_TYPE
    }

-- | Local variable storage: immutable bindings keep the object pointer itself;
-- mutable @let@ bindings hold an alloca address to store/load through.
data LocalLoc = LocArg String   -- ^ reg IS the object pointer (formals, case var)
              | LocSlot String  -- ^ reg is an alloca address (let vars)

-- | Emission state: counters, the two IR sections and string interning.
data CodeGenState = CodeGenState
    { regCount        :: Int
    , labelCount      :: Int
    , strCount        :: Int
    , irBuffer        :: [B.Builder]           -- function bodies, reverse order
    , globalBuffer    :: [B.Builder]           -- types, globals, runtime, reverse order
    , stringConsts    :: Map String String     -- literal content -> global symbol
    , currentFunction :: String
    , currentBlock    :: String                -- block name being emitted into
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

-- | Attributes declared in a class: (name, declared type, init expr), source order.
declaredAttrsOf :: Map ClassName [Feature TypeInfo] -> ClassName -> [(IDName, String, Maybe (Expr TypeInfo))]
declaredAttrsOf classAsts cls =
    [ (n, t, mi) | Attribute _ n t mi <- Map.findWithDefault [] cls classAsts ]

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

            addAttr (am, n) (name, _t, _i) = (Map.insert name n am, n + 1)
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
    , classSpans = spans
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
    -- descendants of a class form a contiguous tag interval (preorder DFS)
    children c = [ n | n <- order, parentClass cEnv n == c ]
    tagOf c = Map.findWithDefault (error ("no tag for " ++ c)) c tags
    subtreeSize c = 1 + sum (map subtreeSize (children c))
    spans = Map.fromList [ (c, (tagOf c, tagOf c + subtreeSize c - 1)) | c <- tagOrder ]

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

-- | Reserved-namespace constructor symbols: user classes may declare methods
-- named @init@ or @new@, so the runtime constructor/init routines must not
-- collide with method symbols.
initSym :: ClassName -> String
initSym cls = "@.ctor.init." ++ cls

ctorSym :: ClassName -> String
ctorSym cls = "@.ctor.new." ++ cls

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
    , currentBlock = "entry"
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
    pure (prefix ++ "." ++ show n)   -- bare block name; uses get a "%" prefix

freshLocal :: IDName -> CodeGen String
freshLocal hint = freshReg (hint ++ ".addr")

setFunction :: IDName -> CodeGen ()
setFunction name = modify' (\st -> st { currentFunction = name, currentBlock = "entry" })

-- | Emit a block header and record it as the active block.
emitLabelBlock :: String -> CodeGen ()
emitLabelBlock l = do
    emitBody (line (l ++ ":"))
    modify' (\st -> st { currentBlock = l })

getBlock :: CodeGen String
getBlock = gets currentBlock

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
            modify' (\s' -> s' { strCount = strCount s' + 1
                               , stringConsts = Map.insert s sym (stringConsts s') })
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
        , "declare i32  @sscanf(ptr, ptr, ...)"
        , "declare ptr  @fgets(ptr, i32, ptr)"
        , "@stdin = external global ptr"
        , "declare i32  @strcmp(ptr, ptr)"
        , "declare i64  @strlen(ptr)"
        , "declare void @exit(i32)"
        , "declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)"
        , ""
        ]

--------------------------------------------------------------------------------
-- Runtime / object-model emission
--------------------------------------------------------------------------------

hdrTy :: String
hdrTy = "{ i64, i64, ptr }"

strBoxTy :: String
strBoxTy = "{ i64, i64, ptr, i32, ptr }"

intBoxTy :: String
intBoxTy = "{ i64, i64, ptr, i32 }"

boolBoxTy :: String
boolBoxTy = "{ i64, i64, ptr, i8 }"

-- | Default pointer stored in an attribute slot of the given declared type.
-- Basic types share static prototype objects (immutable in COOL); every other
-- type defaults to @void@ (null pointer).
defaultPtrOf :: String -> String
defaultPtrOf ty = case ty of
    "Int"    -> "@.proto.Int"
    "Bool"   -> "@.proto.Bool"
    "String" -> "@.proto.String"
    _        -> "null"

-- | Byte-GEP helper: pointer to @off@ bytes into @base@.
byteGep :: String -> String -> Int -> String
byteGep reg base off =
    "  " ++ reg ++ " = getelementptr inbounds i8, ptr " ++ base ++ ", i64 " ++ show off

blockLines :: [String] -> B.Builder
blockLines [] = line ""
blockLines [x] = line x
blockLines (x:xs) = line x <> line "\n" <> blockLines xs

-- | Static per-class name boxes (@type_name@ payloads), the tag->name array,
-- and prototype objects for the basic types.
emitClassNamesAndProtos :: CodeGen ()
emitClassNamesAndProtos = do
    env <- ask
    let tags = sortBy (comparing snd) (Map.toList (classTags env))
    forM_ tags $ \(cls, tag) -> do
        sym <- internStr cls
        emitGlobal . line $
            "@.tn." ++ cls ++ " = private constant " ++ strBoxTy ++ " { i64 " ++ show tag
                ++ ", i64 40, ptr " ++ dispSym cls ++ ", i32 " ++ show (length cls)
                ++ ", ptr " ++ sym ++ " }"
    emitGlobal . line $
        "@.tag_names = private constant [" ++ show (length tags) ++ " x ptr] ["
            ++ intercalate ", " [ "ptr @.tn." ++ c | (c, _) <- tags ] ++ " ]"
    -- dynamic-constructor tag table (for @new SELF_TYPE@)
    emitGlobal . line $
        "@.new_tbl = private constant [" ++ show (length tags) ++ " x ptr] ["
            ++ intercalate ", " [ "ptr @.ctor.new." ++ c | (c, _) <- tags ] ++ " ]"
    -- prototypes for basic types (shared defaults)
    forM_ [("Int", intBoxTy, "i32 0", 32), ("Bool", boolBoxTy, "i8 0", 32)] $
        \(cls, ty, zero, sz) -> do
            tag <- classTagOf cls
            emitGlobal . line $
                "@.proto." ++ cls ++ " = private constant " ++ ty ++ " { i64 " ++ show tag
                    ++ ", i64 " ++ show sz ++ ", ptr " ++ dispSym cls ++ ", " ++ zero ++ " }"
    emptyStr <- internStr ""
    tagStr <- classTagOf "String"
    emitGlobal . line $
        "@.proto.String = private constant " ++ strBoxTy ++ " { i64 " ++ show tagStr
            ++ ", i64 40, ptr " ++ dispSym "String" ++ ", i32 0, ptr " ++ emptyStr ++ " }"

classTagOf :: ClassName -> CodeGen Int
classTagOf cls = asks (fromMaybe (error ("no tag for " ++ cls)) . Map.lookup cls . classTags)

-- | Dispatch tables @\\@.disp.<C>@ for every known class.
emitDispatchTables :: CodeGen ()
emitDispatchTables = do
    env <- ask
    forM_ (Map.toAscList (methodTable env)) $ \(cls, table) -> do
        entries <- forM (Map.toAscList table) $ \(slot, mname) -> do
            owner <- methodOwner cls mname
            pure ("ptr " ++ methodSym owner mname)
        emitGlobal . line $
            dispSym cls ++ " = private constant [" ++ show (length entries) ++ " x ptr] ["
                ++ intercalate ", " entries ++ " ]"

-- | Builtin method bodies: Object methods, IO methods, String methods.
emitBuiltins :: CodeGen ()
emitBuiltins = do
    env <- ask
    let nclasses = Map.size (classTags env)
    abortFmt <- internStr "Abort called from class %s\n"
    fmtS <- internStr "%s"
    fmtD <- internStr "%d"
    -- Object.abort
    t1 <- freshReg "tmp"
    t2 <- freshReg "tmp"
    t3 <- freshReg "tmp"
    t4 <- freshReg "tmp"
    t5 <- freshReg "tmp"
    t6 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @Object.abort(ptr %self) {"
        , "entry:"
        , "  " ++ t1 ++ " = getelementptr inbounds i8, ptr %self, i64 0"
        , "  " ++ t2 ++ " = load i64, ptr " ++ t1
        , "  " ++ t3 ++ " = getelementptr inbounds [" ++ show nclasses ++ " x ptr], ptr @.tag_names, i64 0, i64 " ++ t2
        , "  " ++ t4 ++ " = load ptr, ptr " ++ t3
        , "  " ++ t5 ++ " = getelementptr inbounds i8, ptr " ++ t4 ++ ", i64 32"
        , "  " ++ t6 ++ " = load ptr, ptr " ++ t5
        , "  call i32 (ptr, ...) @printf(ptr " ++ abortFmt ++ ", ptr " ++ t6 ++ ")"
        , "  call void @exit(i32 1)"
        , "  ret ptr null"
        , "}"
        ]
    -- Object.type_name
    n1 <- freshReg "tmp"
    n2 <- freshReg "tmp"
    n3 <- freshReg "tmp"
    n4 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @Object.type_name(ptr %self) {"
        , "entry:"
        , "  " ++ n1 ++ " = getelementptr inbounds i8, ptr %self, i64 0"
        , "  " ++ n2 ++ " = load i64, ptr " ++ n1
        , "  " ++ n3 ++ " = getelementptr inbounds [" ++ show nclasses ++ " x ptr], ptr @.tag_names, i64 0, i64 " ++ n2
        , "  " ++ n4 ++ " = load ptr, ptr " ++ n3
        , "  ret ptr " ++ n4
        , "}"
        ]
    -- Object.copy
    c1 <- freshReg "tmp"
    c2 <- freshReg "tmp"
    c3 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @Object.copy(ptr %self) {"
        , "entry:"
        , "  " ++ c1 ++ " = getelementptr inbounds i8, ptr %self, i64 8"
        , "  " ++ c2 ++ " = load i64, ptr " ++ c1
        , "  " ++ c3 ++ " = call ptr @malloc(i64 " ++ c2 ++ ")"
        , "  call void @llvm.memcpy.p0.p0.i64(ptr " ++ c3 ++ ", ptr %self, i64 " ++ c2 ++ ", i1 false)"
        , "  ret ptr " ++ c3
        , "}"
        ]
    -- IO.out_string
    os1 <- freshReg "tmp"
    os2 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @IO.out_string(ptr %self, ptr %s) {"
        , "entry:"
        , "  " ++ os1 ++ " = getelementptr inbounds i8, ptr %s, i64 32"
        , "  " ++ os2 ++ " = load ptr, ptr " ++ os1
        , "  call i32 (ptr, ...) @printf(ptr " ++ fmtS ++ ", ptr " ++ os2 ++ ")"
        , "  ret ptr %self"
        , "}"
        ]
    -- IO.out_int
    oi1 <- freshReg "tmp"
    oi2 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @IO.out_int(ptr %self, ptr %i) {"
        , "entry:"
        , "  " ++ oi1 ++ " = getelementptr inbounds i8, ptr %i, i64 24"
        , "  " ++ oi2 ++ " = load i32, ptr " ++ oi1
        , "  call i32 (ptr, ...) @printf(ptr " ++ fmtD ++ ", i32 " ++ oi2 ++ ")"
        , "  ret ptr %self"
        , "}"
        ]
    -- IO.in_int: reads a full line via fgets, then parses it with sscanf so
    -- the trailing newline never lingers in stdin (would poison in_string).
    ii1 <- freshReg "inint"
    ii2 <- freshReg "inint"
    ii3 <- freshReg "inint"
    ii4 <- freshReg "inint"
    ii5 <- freshReg "inint"
    ii6 <- freshReg "inint"
    ii7 <- freshReg "inint"
    ii8 <- freshReg "inint"
    ii9 <- freshReg "inint"
    iiA <- freshReg "inint"
    iiB <- freshReg "inint"
    iiC <- freshReg "inint"
    emitBody $ blockLines
        [ "define ptr @IO.in_int(ptr %self) {"
        , "entry:"
        , "  " ++ ii1 ++ " = alloca [1024 x i8], align 16"
        , "  " ++ ii2 ++ " = alloca i32, align 4"
        , "  store i32 0, ptr " ++ ii2
        , "  " ++ ii3 ++ " = load ptr, ptr @stdin"
        , "  " ++ ii4 ++ " = call ptr @fgets(ptr " ++ ii1 ++ ", i32 1024, ptr " ++ ii3 ++ ")"
        , "  " ++ ii5 ++ " = icmp eq ptr " ++ ii4 ++ ", null"
        , "  br i1 " ++ ii5 ++ ", label %ready, label %parse"
        , "parse:"
        , "  " ++ ii6 ++ " = call i32 (ptr, ptr, ...) @sscanf(ptr " ++ ii1 ++ ", ptr " ++ fmtD ++ ", ptr " ++ ii2 ++ ")"
        , "  " ++ ii7 ++ " = icmp eq i32 " ++ ii6 ++ ", 1"
        , "  " ++ ii8 ++ " = load i32, ptr " ++ ii2
        , "  " ++ ii9 ++ " = select i1 " ++ ii7 ++ ", i32 " ++ ii8 ++ ", i32 0"
        , "  store i32 " ++ ii9 ++ ", ptr " ++ ii2
        , "  br label %ready"
        , "ready:"
        , "  " ++ iiA ++ " = load i32, ptr " ++ ii2
        , "  " ++ iiB ++ " = call ptr @.ctor.new.Int()"
        , "  " ++ iiC ++ " = getelementptr inbounds i8, ptr " ++ iiB ++ ", i64 24"
        , "  store i32 " ++ iiA ++ ", ptr " ++ iiC
        , "  ret ptr " ++ iiB
        , "}"
        ]
    -- IO.in_string: reads one line, strips the trailing newline
    is'1 <- freshReg "tmp"
    is'2 <- freshReg "tmp"
    is'3 <- freshReg "tmp"
    is'4 <- freshReg "tmp"
    is'5 <- freshReg "tmp"
    is'6 <- freshReg "tmp"
    isr1 <- freshReg "tmp"
    isr2 <- freshReg "tmp"
    isr3 <- freshReg "tmp"
    isr4 <- freshReg "tmp"
    isr5 <- freshReg "tmp"
    isr6 <- freshReg "tmp"
    isr7 <- freshReg "tmp"
    isr8 <- freshReg "tmp"
    isr9 <- freshReg "tmp"
    isr10 <- freshReg "tmp"
    isr11 <- freshReg "tmp"
    isr12 <- freshReg "tmp"
    isb1 <- freshReg "tmp"
    isb2 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @IO.in_string(ptr %self) {"
        , "entry:"
        , "  " ++ is'1 ++ " = alloca [1024 x i8], align 16"
        , "  " ++ is'2 ++ " = getelementptr inbounds i8, ptr " ++ is'1 ++ ", i64 0"
        , "  store i8 0, ptr " ++ is'2
        , "  " ++ is'3 ++ " = load ptr, ptr @stdin"
        , "  " ++ is'4 ++ " = call ptr @fgets(ptr " ++ is'1 ++ ", i32 1024, ptr " ++ is'3 ++ ")"
        , "  " ++ is'5 ++ " = icmp eq ptr " ++ is'4 ++ ", null"
        , "  br i1 " ++ is'5 ++ ", label %ready, label %strip"
        , "strip:"
        , "  " ++ is'6 ++ " = call i64 @strlen(ptr " ++ is'1 ++ ")"
        , "  " ++ isr1 ++ " = icmp ugt i64 " ++ is'6 ++ ", 0"
        , "  br i1 " ++ isr1 ++ ", label %cut, label %ready"
        , "cut:"
        , "  " ++ isr2 ++ " = sub i64 " ++ is'6 ++ ", 1"
        , "  " ++ isr3 ++ " = getelementptr inbounds i8, ptr " ++ is'1 ++ ", i64 " ++ isr2
        , "  " ++ isr4 ++ " = load i8, ptr " ++ isr3
        , "  " ++ isr5 ++ " = icmp eq i8 " ++ isr4 ++ ", 10"
        , "  " ++ isr6 ++ " = select i1 " ++ isr5 ++ ", i8 0, i8 " ++ isr4
        , "  store i8 " ++ isr6 ++ ", ptr " ++ isr3
        , "  br label %ready"
        , "ready:"
        , "  " ++ isr7 ++ " = call i64 @strlen(ptr " ++ is'1 ++ ")"
        , "  " ++ isr8 ++ " = trunc i64 " ++ isr7 ++ " to i32"
        , "  " ++ isr9 ++ " = call ptr @.ctor.new.String()"
        , "  " ++ isr10 ++ " = getelementptr inbounds i8, ptr " ++ isr9 ++ ", i64 24"
        , "  store i32 " ++ isr8 ++ ", ptr " ++ isr10
        , "  " ++ isr11 ++ " = add i64 " ++ isr7 ++ ", 1"
        , "  " ++ isr12 ++ " = call ptr @malloc(i64 " ++ isr11 ++ ")"
        , "  call void @llvm.memcpy.p0.p0.i64(ptr " ++ isr12 ++ ", ptr " ++ is'1 ++ ", i64 " ++ isr7 ++ ", i1 false)"
        ]
    isb1 <- freshReg "tmp"
    isb2 <- freshReg "tmp"
    emitBody $ blockLines
        [ "  " ++ isb1 ++ " = getelementptr inbounds i8, ptr " ++ isr12 ++ ", i64 " ++ isr7
        , "  store i8 0, ptr " ++ isb1
        , "  " ++ isb2 ++ " = getelementptr inbounds i8, ptr " ++ isr9 ++ ", i64 32"
        , "  store ptr " ++ isr12 ++ ", ptr " ++ isb2
        , "  ret ptr " ++ isr9
        , "}"
        ]
    -- String.length, String.concat, String.substr
    emitStringLength
    emitStringConcat
    emitStringSubstr

-- | @String.length@: boxed Int result.
emitStringLength :: CodeGen ()
emitStringLength = do
    r1 <- freshReg "tmp"
    r2 <- freshReg "tmp"
    r3 <- freshReg "tmp"
    r4 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @String.length(ptr %self) {"
        , "entry:"
        , "  " ++ r1 ++ " = getelementptr inbounds i8, ptr %self, i64 24"
        , "  " ++ r2 ++ " = load i32, ptr " ++ r1
        , "  " ++ r3 ++ " = call ptr @.ctor.new.Int()"
        , "  " ++ r4 ++ " = getelementptr inbounds i8, ptr " ++ r3 ++ ", i64 24"
        , "  store i32 " ++ r2 ++ ", ptr " ++ r4
        , "  ret ptr " ++ r3
        , "}"
        ]

-- | @String.concat(self, s)@: fresh String with copied data.
emitStringConcat :: CodeGen ()
emitStringConcat = do
    r1 <- freshReg "tmp"
    r2 <- freshReg "tmp"
    r3 <- freshReg "tmp"
    r4 <- freshReg "tmp"
    r5 <- freshReg "tmp"
    r6 <- freshReg "tmp"
    r7 <- freshReg "tmp"
    r8 <- freshReg "tmp"
    r9 <- freshReg "tmp"
    r10 <- freshReg "tmp"
    r11 <- freshReg "tmp"
    r12 <- freshReg "tmp"
    r13 <- freshReg "tmp"
    r14 <- freshReg "tmp"
    r15 <- freshReg "tmp"
    r16 <- freshReg "tmp"
    r17 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @String.concat(ptr %self, ptr %s) {"
        , "entry:"
        , "  " ++ r1 ++ " = getelementptr inbounds i8, ptr %self, i64 24"
        , "  " ++ r2 ++ " = load i32, ptr " ++ r1
        , "  " ++ r3 ++ " = getelementptr inbounds i8, ptr %self, i64 32"
        , "  " ++ r4 ++ " = load ptr, ptr " ++ r3
        , "  " ++ r5 ++ " = getelementptr inbounds i8, ptr %s, i64 24"
        , "  " ++ r6 ++ " = load i32, ptr " ++ r5
        , "  " ++ r7 ++ " = getelementptr inbounds i8, ptr %s, i64 32"
        , "  " ++ r8 ++ " = load ptr, ptr " ++ r7
        , "  " ++ r9 ++ " = add nsw i32 " ++ r2 ++ ", " ++ r6
        , "  " ++ r10 ++ " = sext i32 " ++ r9 ++ " to i64"
        , "  " ++ r11 ++ " = sext i32 " ++ r2 ++ " to i64"
        , "  " ++ r12 ++ " = sext i32 " ++ r6 ++ " to i64"
        , "  " ++ r13 ++ " = add i64 " ++ r10 ++ ", 1"
        , "  " ++ r14 ++ " = call ptr @.ctor.new.String()"
        , "  " ++ r15 ++ " = getelementptr inbounds i8, ptr " ++ r14 ++ ", i64 24"
        , "  store i32 " ++ r9 ++ ", ptr " ++ r15
        , "  " ++ r16 ++ " = call ptr @malloc(i64 " ++ r13 ++ ")"
        , "  call void @llvm.memcpy.p0.p0.i64(ptr " ++ r16 ++ ", ptr " ++ r4 ++ ", i64 " ++ r11 ++ ", i1 false)"
        , "  " ++ r17 ++ " = getelementptr inbounds i8, ptr " ++ r16 ++ ", i64 " ++ r11
        , "  call void @llvm.memcpy.p0.p0.i64(ptr " ++ r17 ++ ", ptr " ++ r8 ++ ", i64 " ++ r12 ++ ", i1 false)"
        ]
    s1 <- freshReg "tmp"
    s2 <- freshReg "tmp"
    emitBody $ blockLines
        [ "  " ++ s1 ++ " = getelementptr inbounds i8, ptr " ++ r16 ++ ", i64 " ++ r10
        , "  store i8 0, ptr " ++ s1
        , "  " ++ s2 ++ " = getelementptr inbounds i8, ptr " ++ r14 ++ ", i64 32"
        , "  store ptr " ++ r16 ++ ", ptr " ++ s2
        , "  ret ptr " ++ r14
        , "}"
        ]

-- | @String.substr(self, i, l)@.
emitStringSubstr :: CodeGen ()
emitStringSubstr = do
    r1 <- freshReg "tmp"
    r2 <- freshReg "tmp"
    r3 <- freshReg "tmp"
    r4 <- freshReg "tmp"
    r5 <- freshReg "tmp"
    r6 <- freshReg "tmp"
    r7 <- freshReg "tmp"
    r8 <- freshReg "tmp"
    r9 <- freshReg "tmp"
    r10 <- freshReg "tmp"
    r11 <- freshReg "tmp"
    r12 <- freshReg "tmp"
    r13 <- freshReg "tmp"
    r14 <- freshReg "tmp"
    r15 <- freshReg "tmp"
    emitBody $ blockLines
        [ "define ptr @String.substr(ptr %self, ptr %i, ptr %l) {"
        , "entry:"
        , "  " ++ r1 ++ " = getelementptr inbounds i8, ptr %i, i64 24"
        , "  " ++ r2 ++ " = load i32, ptr " ++ r1
        , "  " ++ r3 ++ " = getelementptr inbounds i8, ptr %l, i64 24"
        , "  " ++ r4 ++ " = load i32, ptr " ++ r3
        , "  " ++ r5 ++ " = getelementptr inbounds i8, ptr %self, i64 32"
        , "  " ++ r6 ++ " = load ptr, ptr " ++ r5
        , "  " ++ r7 ++ " = sext i32 " ++ r2 ++ " to i64"
        , "  " ++ r8 ++ " = sext i32 " ++ r4 ++ " to i64"
        , "  " ++ r9 ++ " = call ptr @.ctor.new.String()"
        , "  " ++ r10 ++ " = getelementptr inbounds i8, ptr " ++ r9 ++ ", i64 24"
        , "  store i32 " ++ r4 ++ ", ptr " ++ r10
        , "  " ++ r11 ++ " = add i64 " ++ r8 ++ ", 1"
        , "  " ++ r12 ++ " = call ptr @malloc(i64 " ++ r11 ++ ")"
        , "  " ++ r13 ++ " = getelementptr inbounds i8, ptr " ++ r6 ++ ", i64 " ++ r7
        , "  call void @llvm.memcpy.p0.p0.i64(ptr " ++ r12 ++ ", ptr " ++ r13 ++ ", i64 " ++ r8 ++ ", i1 false)"
        , "  " ++ r14 ++ " = getelementptr inbounds i8, ptr " ++ r12 ++ ", i64 " ++ r8
        , "  store i8 0, ptr " ++ r14
        , "  " ++ r15 ++ " = getelementptr inbounds i8, ptr " ++ r9 ++ ", i64 32"
        , "  store ptr " ++ r12 ++ ", ptr " ++ r15
        , "  ret ptr " ++ r9
        , "}"
        ]

--------------------------------------------------------------------------------
-- Constructors: @<C>.init and @<C>.new
--------------------------------------------------------------------------------

-- | Object-rooted ancestor chain of a class, base first.
ancestorChain :: ClassEnv -> ClassName -> [ClassName]
ancestorChain cEnv = reverse . go
  where
    go "Object" = ["Object"]
    go c = c : go (parentClass cEnv c)

-- | @<C>.init(self)@: attribute slots in declaration order — explicit
-- initializer expressions are evaluated (with @self@ available, ancestors
-- already initialized); otherwise the type default is stored. Also covers the
-- payload defaults of the basic classes.
emitInitBody :: CodeGenEnv -> ClassName -> CodeGen ()
emitInitBody env cls = do
    let attrs = declaredAttrsOf (classAsts env) cls
    emitBody $ blockLines
        [ "define ptr " ++ initSym cls ++ "(ptr %self) {"
        , "entry:"
        ]
    case cls of
        "Int" -> do
            r <- freshReg "val.p"
            emitBody $ blockLines
                [ byteGep r "%self" intPayloadOff
                , "  store i32 0, ptr " ++ r ]
        "Bool" -> do
            r <- freshReg "val.p"
            emitBody $ blockLines
                [ byteGep r "%self" intPayloadOff
                , "  store i8 0, ptr " ++ r ]
        "String" -> do
            rlen <- freshReg "len.p"
            rdata <- freshReg "data.p"
            sym <- internStr ""
            emitBody $ blockLines
                [ byteGep rlen "%self" stringLenOff
                , "  store i32 0, ptr " ++ rlen
                , byteGep rdata "%self" stringDataOff
                , "  store ptr " ++ sym ++ ", ptr " ++ rdata ]
        _ -> pure ()
    forM_ attrs $ \(name, ty, mInit) -> do
        slot <- attrSlotOf cls name
        p <- freshReg "attr.p"
        v <- case mInit of
            Just i  -> withClass cls (emitExpr i)
            Nothing -> pure (Value "ptr" (defaultPtrOf ty))
        emitBody $ blockLines
            [ byteGep p "%self" (attrOffset slot)
            , "  store ptr " ++ valReg v ++ ", ptr " ++ p ]
    emitBody $ blockLines
        [ "  ret ptr %self"
        , "}"
        ]

-- | Attribute slot in the declaring class; must exist for checked programs.
attrSlotOf :: ClassName -> IDName -> CodeGen Int
attrSlotOf cls name =
    asks (fromMaybe (error ("no attr slot for " ++ cls ++ "." ++ name))
                     . Map.lookup name . Map.findWithDefault Map.empty cls . attrSlots)

-- | Run an action with @self@ / context class set and empty locals.
withClass :: ClassName -> CodeGen a -> CodeGen a
withClass cls act = local (\e -> e { currentCls = cls, locals = Map.empty }) act

-- | @<C>.new()@: malloc, header stores, ancestor init chain.
emitNewBody :: CodeGenEnv -> ClassName -> [ClassName] -> CodeGen ()
emitNewBody env cls chain = do
    let Just tag = Map.lookup cls (classTags env)
        Just size = Map.lookup cls (objectSizes env)
    o <- freshReg "obj"
    rtag <- freshReg "hdr.p"
    rsize <- freshReg "hdr.p"
    rdisp <- freshReg "hdr.p"
    let inits = [ "  call ptr " ++ initSym c ++ "(ptr " ++ o ++ ")" | c <- chain ]
    emitBody $ blockLines $
        [ "define ptr " ++ ctorSym cls ++ "() {"
        , "entry:"
        , "  " ++ o ++ " = call ptr @malloc(i64 " ++ show size ++ ")"
        , byteGep rtag o tagOff
        , "  store i64 " ++ show tag ++ ", ptr " ++ rtag
        , byteGep rsize o sizeOff
        , "  store i64 " ++ show size ++ ", ptr " ++ rsize
        , byteGep rdisp o dispatchOff
        , "  store ptr " ++ dispSym cls ++ ", ptr " ++ rdisp
        ] ++ inits ++
        [ "  ret ptr " ++ o
        , "}"
        ]

emitConstructors :: CodeGen ()
emitConstructors = do
    env <- ask
    forM_ (classOrder env) $ \cls ->
        let chain = ancestorChain (classEnv env) cls
        in emitInitBody env cls >> emitNewBody env cls chain

--------------------------------------------------------------------------------
-- Expression codegen
--------------------------------------------------------------------------------

typeOf :: Expr TypeInfo -> String
typeOf (Assign a _ _) = snd a
typeOf (MethodCall a _ _ _) = snd a
typeOf (MethodCallAt a _ _ _ _) = snd a
typeOf (If a _ _ _) = snd a
typeOf (While a _ _) = snd a
typeOf (Block a _) = snd a
typeOf (Let a _ _) = snd a
typeOf (Case a _ _) = snd a
typeOf (New a _) = snd a
typeOf (IsVoid a _) = snd a
typeOf (Add a _ _) = snd a
typeOf (Sub a _ _) = snd a
typeOf (Mult a _ _) = snd a
typeOf (Div a _ _) = snd a
typeOf (Complement a _) = snd a
typeOf (Lt a _ _) = snd a
typeOf (Le a _ _) = snd a
typeOf (Eq a _ _) = snd a
typeOf (Neg a _) = snd a
typeOf (ConstId a _) = snd a
typeOf (ConstInt a _) = snd a
typeOf (BoolConst a _) = snd a
typeOf (ConstStr a _) = snd a

-- | @self@ as a value.
selfValue :: Value
selfValue = Value "ptr" "%self"

-- | Load a ptr through an address register.
loadPtr :: String -> CodeGen String
loadPtr a = do
    r <- freshReg "load.p"
    emitBody (line ("  " ++ r ++ " = load ptr, ptr " ++ a))
    pure r

-- | GEP + load: pointer to an attribute slot of @self@, then its content.
loadAttrSlot :: Int -> CodeGen String
loadAttrSlot k = do
    p <- freshReg "attr.p"
    emitBody (line (byteGep p "%self" (attrOffset k)))
    loadPtr p

-- | Read a variable: local slots, then @self@, then attribute slots.
resolveVar :: IDName -> CodeGen Value
resolveVar x = do
    env <- ask
    case Map.lookup x (locals env) of
        Just (LocArg r)  -> pure (Value "ptr" r)
        Just (LocSlot a) -> Value "ptr" <$> loadPtr a
        Nothing
            | x == "self" -> pure selfValue
            | otherwise -> do
                slot <- attrSlotOf (currentCls env) x
                Value "ptr" <$> loadAttrSlot slot

-- | Write a variable: let-slot, or attribute slot of @self@.
-- Assigning to a formal is rejected by the semantic checker.
writeVar :: IDName -> Value -> CodeGen ()
writeVar x v = do
    env <- ask
    case Map.lookup x (locals env) of
        Just (LocSlot a) -> emitBody (line ("  store ptr " ++ valReg v ++ ", ptr " ++ a))
        Just (LocArg _)  -> error "assign to formal (checker should reject)"
        Nothing -> do
            slot <- attrSlotOf (currentCls env) x
            p <- freshReg "attr.p"
            emitBody (line (byteGep p "%self" (attrOffset slot)))
            emitBody (line ("  store ptr " ++ valReg v ++ ", ptr " ++ p))

-- | Allocation for a mutable binding.
emitAlloca :: IDName -> CodeGen String
emitAlloca hint = do
    a <- freshLocal hint
    emitBody (line ("  " ++ a ++ " = alloca ptr"))
    pure a

-- | Unbox the Int payload (i32) of an object.
unboxInt :: Value -> CodeGen String
unboxInt v = do
    p <- freshReg "int.p"
    n <- freshReg "int"
    emitBody $ blockLines
        [ byteGep p (valReg v) intPayloadOff
        , "  " ++ n ++ " = load i32, ptr " ++ p ]
    pure n

-- | Unbox the Bool payload (i8) of an object.
unboxBool :: Value -> CodeGen String
unboxBool v = do
    p <- freshReg "bool.p"
    b <- freshReg "bool"
    emitBody $ blockLines
        [ byteGep p (valReg v) intPayloadOff
        , "  " ++ b ++ " = load i8, ptr " ++ p ]
    pure b

-- | Box an i32 into a fresh Int object.
boxInt :: String -> CodeGen Value
boxInt n = do
    o <- freshReg "obj"
    p <- freshReg "payload.p"
    emitBody $ blockLines
        [ "  " ++ o ++ " = call ptr @.ctor.new.Int()"
        , byteGep p o intPayloadOff
        , "  store i32 " ++ n ++ ", ptr " ++ p ]
    pure (Value "ptr" o)

-- | Box an i1 (comparison result) into a fresh Bool object.
boxBool :: String -> CodeGen Value
boxBool v = do
    o <- freshReg "obj"
    p <- freshReg "payload.p"
    b <- freshReg "bit"
    emitBody $ blockLines
        [ "  " ++ o ++ " = call ptr @.ctor.new.Bool()"
        , "  " ++ b ++ " = zext i1 " ++ v ++ " to i8"
        , byteGep p o intPayloadOff
        , "  store i8 " ++ b ++ ", ptr " ++ p ]
    pure (Value "ptr" o)

-- | Data pointer of a String object.
strDataPtr :: Value -> CodeGen String
strDataPtr v = do
    p <- freshReg "data.p"
    emitBody (line (byteGep p (valReg v) stringDataOff))
    loadPtr p

-- | Binary Int operation: unbox both operands, @op i32@, box the result.
emitIntBin :: String -> Expr TypeInfo -> Expr TypeInfo -> CodeGen Value
emitIntBin op l r = do
    lv <- emitExpr l
    rv <- emitExpr r
    a <- unboxInt lv
    b <- unboxInt rv
    res <- freshReg "int"
    emitBody (line ("  " ++ res ++ " = " ++ op ++ " i32 " ++ a ++ ", " ++ b))
    boxInt res

-- | Integer comparison (slt / sle): box the Bool result.
emitIntCmp :: String -> Expr TypeInfo -> Expr TypeInfo -> CodeGen Value
emitIntCmp pred l r = do
    lv <- emitExpr l
    rv <- emitExpr r
    a <- unboxInt lv
    b <- unboxInt rv
    res <- freshReg "cond"
    emitBody (line ("  " ++ res ++ " = icmp " ++ pred ++ " i32 " ++ a ++ ", " ++ b))
    boxBool res

-- | Equality with COOL semantics: value comparison for Int/Bool/String,
-- pointer identity for other objects. The checker guarantees equal types.
-- When either operand may be void (anything other than @self@ or a fresh
-- @new@), comparison short-circuits to pointer identity — so void = void is
-- true, void vs. any object is false, and no operand is ever dereferenced.
emitEq :: Expr TypeInfo -> Expr TypeInfo -> CodeGen Value
emitEq l r = do
    lv <- emitExpr l
    rv <- emitExpr r
    if provablyNonNull l && provablyNonNull r
        then boxBool =<< eqPrimitive (typeOf l) lv rv
        else do
            lz <- freshReg "voidchk.l"
            rz <- freshReg "voidchk.r"
            anyv <- freshReg "voidchk"
            lvoid <- freshLabel "eq.void"
            lok <- freshLabel "eq.ok"
            ljoin <- freshLabel "eq.join"
            emitBody $ blockLines
                [ "  " ++ lz ++ " = icmp eq ptr " ++ valReg lv ++ ", null"
                , "  " ++ rz ++ " = icmp eq ptr " ++ valReg rv ++ ", null"
                , "  " ++ anyv ++ " = or i1 " ++ lz ++ ", " ++ rz
                , "  br i1 " ++ anyv ++ ", label %" ++ lvoid ++ ", label %" ++ lok
                ]
            emitLabelBlock lvoid
            cvoid <- freshReg "cmp"
            emitBody $ blockLines
                [ "  " ++ cvoid ++ " = icmp eq ptr " ++ valReg lv ++ ", " ++ valReg rv
                , "  br label %" ++ ljoin
                ]
            emitLabelBlock lok
            cval <- eqPrimitive (typeOf l) lv rv
            blkOk <- getBlock
            emitBody (line ("  br label %" ++ ljoin))
            emitLabelBlock ljoin
            res <- freshReg "eq.join"
            emitBody (line ("  " ++ res ++ " = phi i1 [ " ++ cvoid ++ ", %" ++ lvoid
                            ++ " ], [ " ++ cval ++ ", %" ++ blkOk ++ " ]"))
            boxBool res
  where
    eqPrimitive ty lv rv = case ty of
        "Int" -> do
            a <- unboxInt lv
            b <- unboxInt rv
            freshEq "icmp eq i32" a b
        "Bool" -> do
            a <- unboxBool lv
            b <- unboxBool rv
            freshEq "icmp eq i8" a b
        "String" -> do
            a <- strDataPtr lv
            b <- strDataPtr rv
            c <- freshReg "strcmp"
            eq <- freshReg "cond"
            emitBody $ blockLines
                [ "  " ++ c ++ " = call i32 @strcmp(ptr " ++ a ++ ", ptr " ++ b ++ ")"
                ]
            n <- freshReg "cmp"
            emitBody $ line $ "  " ++ n ++ " = icmp eq i32 " ++ c ++ ", 0"
            pure n
        _ -> do
            eq <- freshReg "cmp"
            emitBody (line ("  " ++ eq ++ " = icmp eq ptr " ++ valReg lv ++ ", " ++ valReg rv))
            pure eq
    freshEq op a b = do
        c <- freshReg "cmp"
        emitBody (line ("  " ++ c ++ " = " ++ op ++ " " ++ a ++ ", " ++ b))
        pure c

-- | Indirect/direct call: @target(ptr recv, ptr arg...)@ -> boxed result.
emitCall :: String -> Value -> [Value] -> CodeGen Value
emitCall target recv args = do
    r <- freshReg "call"
    let operands = intercalate ", "
            (("ptr " ++ valReg recv) : [ "ptr " ++ valReg a | a <- args ])
    emitBody (line ("  " ++ r ++ " = call ptr " ++ target ++ "(" ++ operands ++ ")"))
    pure (Value "ptr" r)

-- | Argument-free call (constructors, @new SELF_TYPE@ through the tag table).
emitCall0 :: String -> [Value] -> CodeGen Value
emitCall0 target argv = do
    r <- freshReg "call"
    let operands = intercalate ", " [ "ptr " ++ valReg a | a <- argv ]
    emitBody (line ("  " ++ r ++ " = call ptr " ++ target ++ "(" ++ operands ++ ")"))
    pure (Value "ptr" r)

-- | Dynamic dispatch through the receiver's runtime dispatch table.
-- The slot index is computed from the receiver's static type (or the context
-- class for SELF_TYPE); vtables are prefix-aligned across the chain.
emitDispatch :: IDName -> IDName -> Value -> [Value] -> CodeGen Value
emitDispatch recvTy m recv args = do
    env <- ask
    let tgt = if recvTy == "SELF_TYPE" then currentCls env else recvTy
    slot <- asks (fromMaybe (error ("no slot for " ++ tgt ++ "." ++ m))
                              . Map.lookup m . Map.findWithDefault Map.empty tgt . methodSlots)
    pd <- freshReg "disp.p"
    dd <- freshReg "disp"
    pf <- freshReg "fslot.p"
    f <- freshReg "fslot"
    emitBody $ blockLines
        [ byteGep pd (valReg recv) dispatchOff
        , "  " ++ dd ++ " = load ptr, ptr " ++ pd
        , "  " ++ pf ++ " = getelementptr inbounds ptr, ptr " ++ dd ++ ", i64 " ++ show slot
        , "  " ++ f ++ " = load ptr, ptr " ++ pf
        ]
    emitCall f recv args

-- | Static dispatch @e@C.m(args)@: direct call to the declaring class symbol.
emitStaticCall :: ClassName -> IDName -> Value -> [Value] -> CodeGen Value
emitStaticCall c m recv args = do
    owner <- methodOwner c m
    emitCall (methodSym owner m) recv args

-- | Expressions whose value can never be void: @self@ and fresh allocations.
provablyNonNull :: Expr TypeInfo -> Bool
provablyNonNull (ConstId _ "self") = True
provablyNonNull (New _ _)          = True
provablyNonNull _                  = False

-- | Runtime guard: if @v@ may be the void (null) value, branch to an abort
-- printing @msg@ and exiting with status 1. Emits nothing when the source
-- expression is guaranteed non-null (@self@ or a fresh @new@).
emitVoidAbortCheck :: Expr TypeInfo -> Value -> IDName -> CodeGen ()
emitVoidAbortCheck srcExpr v msg = unless (provablyNonNull srcExpr) $ do
    z <- freshReg "voidchk"
    lab <- freshLabel "void.abort"
    lok <- freshLabel "notvoid"
    emitBody $ blockLines
        [ "  " ++ z ++ " = icmp eq ptr " ++ valReg v ++ ", null"
        , "  br i1 " ++ z ++ ", label %" ++ lab ++ ", label %" ++ lok
        ]
    fmt <- internStr msg
    emitBody $ blockLines
        [ lab ++ ":"
        , "  call i32 (ptr, ...) @printf(ptr " ++ fmt ++ ")"
        , "  call void @exit(i32 1)"
        , "  unreachable"
        ]
    emitLabelBlock lok

emitExpr :: Expr TypeInfo -> CodeGen Value
emitExpr (Assign _ x e) = do
    v <- emitExpr e
    writeVar x v
    pure v

emitExpr (MethodCall _ e m args) = do
    recv <- emitExpr e
    argv <- mapM emitExpr args
    emitVoidAbortCheck e recv "Dispatch on void.\n"
    emitDispatch (typeOf e) m recv argv

emitExpr (MethodCallAt _ e c m args) = do
    recv <- emitExpr e
    argv <- mapM emitExpr args
    emitVoidAbortCheck e recv "Dispatch on void.\n"
    emitStaticCall c m recv argv

emitExpr (If _ c t e) = do
    cv <- emitExpr c
    cb <- unboxBool cv
    z <- freshReg "cond"
    lt <- freshLabel "then"
    le <- freshLabel "else"
    lj <- freshLabel "join"
    emitBody $ blockLines
        [ "  " ++ z ++ " = icmp ne i8 " ++ cb ++ ", 0"
        , "  br i1 " ++ z ++ ", label %" ++ lt ++ ", label %" ++ le
        ]
    emitLabelBlock lt
    tv <- emitExpr t
    bt <- getBlock                 -- actual block that branches to the join
    emitBody (line ("  br label %" ++ lj))
    emitLabelBlock le
    ev <- emitExpr e
    be <- getBlock
    emitBody (line ("  br label %" ++ lj))
    emitLabelBlock lj
    r <- freshReg "join"
    emitBody (line ("  " ++ r ++ " = phi ptr [ " ++ valReg tv ++ ", %" ++ bt
                    ++ " ], [ " ++ valReg ev ++ ", %" ++ be ++ " ]"))
    pure (Value "ptr" r)

emitExpr (While _ c b) = do
    l0 <- freshLabel "while"
    l1 <- freshLabel "while.body"
    l2 <- freshLabel "while.done"
    emitBody (line ("  br label %" ++ l0))
    emitLabelBlock l0
    cv <- emitExpr c
    cb <- unboxBool cv
    z <- freshReg "cond"
    emitBody $ blockLines
        [ "  " ++ z ++ " = icmp ne i8 " ++ cb ++ ", 0"
        , "  br i1 " ++ z ++ ", label %" ++ l1 ++ ", label %" ++ l2
        ]
    emitLabelBlock l1
    _ <- emitExpr b
    emitBody (line ("  br label %" ++ l0))
    emitLabelBlock l2
    pure (Value "ptr" "null")          -- while yields void

emitExpr (Block _ xs) = do
    vs <- mapM emitExpr xs
    pure (if null vs then Value "ptr" "null" else last vs)

-- | Sequential @let@: each binding is visible to the following ones.
emitExpr (Let _ binds body) = go binds
  where
    go [] = emitExpr body
    go (LetBinding _ name ty mbInit : bs) = do
        a <- emitAlloca name
        v <- case mbInit of
            Just i  -> emitExpr i
            Nothing -> pure (Value "ptr" (defaultPtrOf ty))
        emitBody (line ("  store ptr " ++ valReg v ++ ", ptr " ++ a))
        local (\e -> e { locals = Map.insert name (LocSlot a) (locals e) }) (go bs)

emitExpr (Case _ scrut branches) = emitCase scrut branches

emitExpr (New _ cls)
    | cls == "SELF_TYPE" = do                  -- dynamic: constructor tag table
        env <- ask
        let nclasses = Map.size (classTags env)
        p <- freshReg "tag.p"
        t <- freshReg "tag"
        pf <- freshReg "fslot.p"
        f <- freshReg "fslot"
        emitBody $ blockLines
            [ byteGep p "%self" tagOff
            , "  " ++ t ++ " = load i64, ptr " ++ p
            , "  " ++ pf ++ " = getelementptr inbounds [" ++ show nclasses ++ " x ptr], ptr @.new_tbl, i64 0, i64 " ++ t
            , "  " ++ f ++ " = load ptr, ptr " ++ pf
            ]
        emitCall0 f []
    | otherwise = emitCall0 (ctorSym cls) []

emitExpr (IsVoid _ e) = do
    v <- emitExpr e
    c <- freshReg "voidcmp"
    emitBody (line ("  " ++ c ++ " = icmp eq ptr " ++ valReg v ++ ", null"))
    boxBool c

emitExpr (Add _ l r) = emitIntBin "add nsw" l r
emitExpr (Sub _ l r) = emitIntBin "sub nsw" l r
emitExpr (Mult _ l r) = emitIntBin "mul nsw" l r

emitExpr (Neg _ e) = do              -- unary minus: 0 - x
    v <- emitExpr e
    a <- unboxInt v
    res <- freshReg "int"
    emitBody (line ("  " ++ res ++ " = sub nsw i32 0, " ++ a))
    boxInt res

emitExpr (Complement _ e) = do       -- ~x == (x xor -1) == -(x+1)
    v <- emitExpr e
    a <- unboxInt v
    res <- freshReg "int"
    emitBody (line ("  " ++ res ++ " = xor i32 " ++ a ++ ", -1"))
    boxInt res

emitExpr (Div _ l r) = emitDiv l r
emitExpr (Lt _ l r) = emitIntCmp "slt" l r
emitExpr (Le _ l r) = emitIntCmp "sle" l r
emitExpr (Eq _ l r) = emitEq l r

emitExpr (ConstInt _ n) = do
    o <- freshReg "obj"
    p <- freshReg "payload.p"
    emitBody $ blockLines
        [ "  " ++ o ++ " = call ptr @.ctor.new.Int()"
        , byteGep p o intPayloadOff
        , "  store i32 " ++ show n ++ ", ptr " ++ p ]
    pure (Value "ptr" o)

emitExpr (BoolConst _ b) = do
    o <- freshReg "obj"
    p <- freshReg "payload.p"
    emitBody $ blockLines
        [ "  " ++ o ++ " = call ptr @.ctor.new.Bool()"
        , byteGep p o intPayloadOff
        , "  store i8 " ++ (if b then "1" else "0") ++ ", ptr " ++ p ]
    pure (Value "ptr" o)

emitExpr (ConstStr _ s) = do
    sym <- internStr s
    o <- freshReg "obj"
    plen <- freshReg "len.p"
    pd <- freshReg "data.p"
    emitBody $ blockLines
        [ "  " ++ o ++ " = call ptr @.ctor.new.String()"
        , byteGep plen o stringLenOff
        , "  store i32 " ++ show (length s) ++ ", ptr " ++ plen
        , byteGep pd o stringDataOff
        , "  store ptr " ++ sym ++ ", ptr " ++ pd ]
    pure (Value "ptr" o)

emitExpr (ConstId _ name) = resolveVar name

-- | Division with a divide-by-zero runtime check.
emitDiv :: Expr TypeInfo -> Expr TypeInfo -> CodeGen Value
emitDiv l r = do
    lv <- emitExpr l
    rv <- emitExpr r
    a <- unboxInt lv
    b <- unboxInt rv
    z <- freshReg "zchk"
    lok <- freshLabel "div.ok"
    ldz <- freshLabel "div.zero"
    emitBody $ blockLines
        [ "  " ++ z ++ " = icmp eq i32 " ++ b ++ ", 0"
        , "  br i1 " ++ z ++ ", label %" ++ ldz ++ ", label %" ++ lok
        ]
    fmt <- internStr "Division by zero.\n"
    emitBody $ blockLines
        [ ldz ++ ":"
        , "  call i32 (ptr, ...) @printf(ptr " ++ fmt ++ ")"
        , "  call void @exit(i32 1)"
        , "  unreachable"
        ]
    emitBody (line (lok ++ ":"))
    res <- freshReg "int"
    emitBody (line ("  " ++ res ++ " = sdiv i32 " ++ a ++ ", " ++ b))
    boxInt res

-- | @case e of x : T => b@ chain. Branches select on the object's tag being
-- EQUAL to the branch type's tag (matching the CoolToJS-derived golden
-- semantics for hs.cl), tested in source order; a failed chain goes to the
-- abort block.
emitCase :: Expr TypeInfo -> [CaseStructure TypeInfo] -> CodeGen Value
emitCase scrutE branches = do
    env <- ask
    scr <- emitExpr scrutE
    emitVoidAbortCheck scrutE scr "Case on void.\n"
    lj <- freshLabel "case.join"
    ldz <- freshLabel "case.abort"
    tests <- mapM (const (freshLabel "case.test")) branches
    bodies <- mapM (const (freshLabel "case.body")) branches
    let tags = [ classTagOf' ty | CaseStructure _ _ ty _ <- branches ]
        classTagOf' t = fromMaybe (error ("no tag for " ++ t)) (Map.lookup t (classTags env))
    p <- freshReg "tag.p"
    tg <- freshReg "tag"
    firstTest <- case tests of
        (t:_) -> pure t
        []    -> error "emitCase: no tests"
    emitBody $ blockLines
        [ byteGep p (valReg scr) tagOff
        , "  " ++ tg ++ " = load i64, ptr " ++ p
        , "  br label %" ++ firstTest
        ]
    forM_ (zip4 tests (drop 1 tests ++ [ldz]) bodies tags) $
        \(testL, nextL, bodyL, tag) -> do
            hit <- freshReg "hit"
            emitLabelBlock testL
            emitBody $ blockLines
                [ "  " ++ hit ++ " = icmp eq i64 " ++ tg ++ ", " ++ show tag
                , "  br i1 " ++ hit ++ ", label %" ++ bodyL ++ ", label %" ++ nextL
                ]
    emitBody $ blockLines
        [ ldz ++ ":"
        , "  call ptr @Object.abort(ptr " ++ valReg scr ++ ")"
        , "  unreachable"
        ]
    results <- forM (zip branches bodies) $ \(CaseStructure _ name _ body, bodyL) -> do
        emitLabelBlock bodyL
        v <- local (\e -> e { locals = Map.insert name (LocArg (valReg scr)) (locals e) })
                   (emitExpr body)
        bb <- getBlock                 -- actual block that branches to the join
        emitBody (line ("  br label %" ++ lj))
        pure (v, bb)
    emitLabelBlock lj
    r <- freshReg "join"
    emitBody (line ("  " ++ r ++ " = phi ptr " ++ intercalate ", "
        [ "[ " ++ valReg v ++ ", %" ++ l ++ " ]" | (v, l) <- results ]))
    pure (Value "ptr" r)

zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4 as bs cs ds
zip4 _ _ _ _ = []

--------------------------------------------------------------------------------
-- Method bodies and program entry
--------------------------------------------------------------------------------

userMethodsOf :: Map ClassName [Feature TypeInfo]
              -> ClassName -> [(IDName, [Formal TypeInfo], Expr TypeInfo)]
userMethodsOf ca cls =
    [ (n, fms, bd) | Method _ n fms _ bd <- Map.findWithDefault [] cls ca ]

-- | Emit every user-declared method body, in class/feature declaration order.
emitUserMethods :: CodeGen ()
emitUserMethods = do
    env <- ask
    forM_ (classOrder env) $ \cls ->
        forM_ (userMethodsOf (classAsts env) cls) $ \(nm, fmls, body) -> do
            setFunction (methodSym cls nm)
            emitBody (line ("define ptr " ++ methodSym cls nm ++ "(ptr %self"
                            ++ concat [ ", ptr %arg." ++ fn | Formal _ fn _ <- fmls ]
                            ++ ") {\nentry:"))
            let loc = Map.fromList
                    [ (fn, LocArg ("%arg." ++ fn)) | Formal _ fn _ <- fmls ]
            v <- local (\e -> e { currentCls = cls, locals = loc }) (emitExpr body)
            emitBody $ blockLines
                [ "  ret ptr " ++ valReg v
                , "}"
                ]

-- | Program entry: construct @Main@, run @main@.
emitMain :: CodeGen ()
emitMain = do
    m <- freshReg "main.obj"
    r <- freshReg "drop"
    emitBody $ blockLines
        [ "define i32 @main() {"
        , "entry:"
        , "  " ++ m ++ " = call ptr @.ctor.new.Main()"
        , "  " ++ r ++ " = call ptr @Main.main(ptr " ++ m ++ ")"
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
        emitClassNamesAndProtos
        emitDispatchTables
        emitBuiltins
        emitConstructors
        emitUserMethods
        emitMain
