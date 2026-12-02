module Semantic
(ClassEnv(..),
 MethodEnv(..),
 AttrEnv(..),
 ObjectEnv(..),
 MethodSig(..),
 TypeInfo,
 findMethodWithOwner,
 findMethod,
 semanticAnalysis,
 getExprType)
where

import qualified Data.Map as Map
import Control.Monad.Reader
import Control.Monad(zipWithM_)
import Control.Monad(foldM)
import Control.Monad.State
import Data.Maybe (fromMaybe)
import Data.List (nub, intercalate)
import AST (Class (..), Expr(..), Feature(..), Formal(..),LetBinding(..),CaseStructure(..), Program(..))
import Lexer (Posicao(..))
import Text.Megaparsec hiding (State)

type ClassName = String
type IDName = String
type TypeName = String
type TypeInfo = (Posicao,String)

-- no ambiente de uma classe, mapeamos uma classe ao seu pai
type ClassEnv = Map.Map ClassName ClassName

data MethodSig = MethodSig
    { formals :: [TypeName]
    , returnType :: TypeName
    } deriving (Show,Eq)

-- métodos são associados a sua classe, e portanto seu ambiente também
type MethodEnv = Map.Map ClassName (Map.Map IDName MethodSig)

type ObjectEnv = Map.Map IDName TypeName

type AttrEnv = Map.Map String (Map.Map String String)

data Env = Env
    { classEnv :: ClassEnv
    , methodEnv :: MethodEnv
    , objectEnv :: ObjectEnv
    , currentClass :: ClassName
    }
type TypeCheck a = ReaderT Env (State [String]) a 

baseClassEnv :: ClassEnv
baseClassEnv = Map.fromList [
     ("Object", ""),
     ("IO", "Object"),
     ("Int", "Object"),
     ("String", "Object"),
     ("Bool", "Object")
     ]

baseMethodEnv :: MethodEnv
baseMethodEnv = Map.fromList [
    ("Object", Map.fromList
        [ ("abort", MethodSig [] "Object"), ("type_name", MethodSig[] "String"), ("copy", MethodSig [] "SELF_TYPE")]),
    ("IO", Map.fromList
        [ ("out_string", MethodSig ["String"] "SELF_TYPE"), ("out_int", MethodSig["Int"] "SELF_TYPE"), ("in_string", MethodSig [] "String"),("in_int", MethodSig [] "Int")]),
    ("String", Map.fromList
        [ ("length", MethodSig [] "Int"), ("concat", MethodSig["String"] "String"), ("substr", MethodSig ["Int", "Int"] "String")] ),
    ("Int", Map.empty),
    ("Bool", Map.empty)
    ]

buildAttrEnv :: ClassEnv -> [Class Posicao] -> ([String], AttrEnv)
buildAttrEnv cEnv classes = 
    let
        shallowEnv :: Map.Map String [(Posicao, String, String)]
        shallowEnv = Map.fromList [(name, getAttrs features) | Class _ name _ features <- classes ]

        getAttrs features = [ (pos,attrName, attrType) | Attribute pos attrName attrType _ <- features]

        processClass (accErrors, accEnv) (Class _ className _ _) = 

            let declared = Map.findWithDefault [] className shallowEnv

                ancestors = drop 1 (createInheritancePath cEnv className)

                inherited = concatMap (\anc -> Map.findWithDefault [] anc shallowEnv) ancestors
                
                inheritedNames = map (\(_, name, _) -> name) inherited

                shadowErrors = [ "Linha " ++ show (line pos) ++ ": Atributo '" ++ name ++ "' não pode redefinir um atributo herdado " | (pos,name, _) <- declared, name `elem` inheritedNames]

                inheritedMap = Map.fromList [ (name,t) | (_,name,t) <- inherited]
                declaredMap = Map.fromList [(name,t) | (_,name,t) <- declared]
                fullClassMap = Map.union declaredMap inheritedMap --left biased
            in (accErrors ++ shadowErrors, Map.insert className fullClassMap accEnv)
        (allErrors,finalAttrEnv) = foldl' processClass ([], Map.empty) classes
    in (allErrors,finalAttrEnv)


buildEnvs :: [Class Posicao] -> (ClassEnv, MethodEnv)
buildEnvs classes = (finalClassEnv, finalMethodEnv)
    where
        finalClassEnv = foldl' addClass baseClassEnv classes
        
        addClass env (Class _ className parentName _ ) = 
            Map.insert className (fromMaybe "Object" parentName) env

        finalMethodEnv = foldl' addClassMethods baseMethodEnv classes
        
        addClassMethods env (Class _ className _ features) = 
            let classMethods = foldl' addMethod Map.empty features
            in Map.insert className classMethods env

        addMethod env (Method _  methodName formals returnType _ ) =
            let getFormalType (Formal _ _ typeName) = typeName
                argTypes = map getFormalType formals
                signature = MethodSig argTypes returnType
            in Map.insert methodName signature env

        addMethod env (Attribute _ _ _ _) = env
                

getExprType :: Expr TypeInfo -> String
getExprType expr = snd (getExprInfo expr)
    where
        getExprInfo (ConstInt info _) = info
        getExprInfo (ConstStr info _) = info
        getExprInfo (BoolConst info _) = info
        getExprInfo (ConstId info _) = info
        getExprInfo (Neg info _) = info
        getExprInfo (Complement info _) = info
        getExprInfo (New info _) = info
        getExprInfo (IsVoid info _) = info
        getExprInfo (Block info _) = info
        getExprInfo (Assign info _ _) = info
        getExprInfo (Let info _ _) = info
        getExprInfo (Case info _ _) = info
        getExprInfo (Add info _ _) = info
        getExprInfo (Sub info _ _) = info
        getExprInfo (Mult info _ _) = info
        getExprInfo (Div info _ _) = info
        getExprInfo (Lt info _ _) = info
        getExprInfo (Le info _ _) = info
        getExprInfo (Eq info _ _) = info
        getExprInfo (If info _ _ _) = info
        getExprInfo (While info _ _) = info
        getExprInfo (MethodCall info _ _ _) = info
        getExprInfo (MethodCallAt info _ _ _ _ ) = info

-- | Parent class as recorded in the class environment. The root @Object@
-- maps to @""@; everything else defaults to @Object@.
parentClass :: ClassEnv -> ClassName -> ClassName
parentClass cEnv c = fromMaybe "Object" (Map.lookup c cEnv)

-- | Method lookup through the inheritance chain. Returns the signature plus
-- the most-derived class that actually declares the method.
findMethodWithOwner :: ClassEnv -> MethodEnv -> ClassName -> IDName -> Maybe (ClassName, MethodSig)
findMethodWithOwner cEnv mEnv className methodName = go className
  where
    go c
        | null c = Nothing
        | Just sig <- Map.lookup methodName =<< Map.lookup c mEnv = Just (c, sig)
        | otherwise = go (parentClass cEnv c)

findMethod :: ClassEnv -> MethodEnv -> ClassName -> IDName -> Maybe MethodSig
findMethod cEnv mEnv className methodName = snd <$> findMethodWithOwner cEnv mEnv className methodName

    
validateHierarchy :: ClassEnv -> [String]
validateHierarchy env =
   nub $ concatMap checkClass (Map.keys env)
   where
    checkClass :: ClassName -> [String]
    checkClass start = walk start []

    walk :: ClassName -> [ClassName] -> [String]
    walk current visited 
            | current `elem` visited = 
                let cyclePath = intercalate " -> " (reverse (current:visited))
                in ["Erro semântico: Herança cíclica detectada: " ++ cyclePath]

            | current == "Object" = []
            | current == ""       = []

            | otherwise = case Map.lookup current env of
                Nothing -> ["Erro semântico: A classe " ++ current ++ " não foi definida."]
                Just parent -> if parent `elem` ["Int", "String", "Bool"]
                then ["Erro semântico: A classe " ++ current ++ " não deve herdar da classe " ++ parent]
                else walk parent (current:visited)

wrapPass1 :: [Class Posicao] ->  ([String],ClassEnv, MethodEnv, AttrEnv)
wrapPass1 ast = 
    let (cEnv,mEnv) = buildEnvs ast
        hierarchyErrors = validateHierarchy cEnv

        missingMainError = validateMainMethod mEnv

        (attrErrors,aEnv) = buildAttrEnv cEnv ast

        allErrors = hierarchyErrors ++ missingMainError ++ attrErrors
    in (allErrors, cEnv, mEnv, aEnv)

reportErrors :: String -> TypeCheck()
reportErrors msg = modify (\error -> error ++ [msg])

tempLocalVar :: String -> String -> TypeCheck a -> TypeCheck a
tempLocalVar varName varType = 
    local(\env ->
         let newEnv = Map.insert varName varType (objectEnv env)
         in env { objectEnv = newEnv} )


isSubtype :: ClassEnv -> String -> String -> String -> Bool
isSubtype classEnv currentClass t1 t2 
    | t1 == t2 = True
    | t2 == "Object" = True
    | t1 == "SELF_TYPE" = isSubtype classEnv currentClass currentClass t2
    | t2 == "SELF_TYPE" = False
    
    | otherwise = 
        case Map.lookup t1 classEnv of
            Just parent ->
                if parent == ""
                    then False
                    else isSubtype classEnv currentClass parent t2
            Nothing -> False

assertSubtype :: String -> String -> TypeCheck Bool
assertSubtype t1 t2 = do
    env <- ask
    return $ isSubtype (classEnv env) (currentClass env) t1 t2


createInheritancePath :: ClassEnv -> String -> [String]
createInheritancePath classEnv className = 
    className : case Map.lookup className classEnv of
        Just "" -> ["Object"] --potencialmente redundante
        Just "Object" -> ["Object"]
        Just parent -> createInheritancePath classEnv parent
        Nothing -> ["Object"]


findLowestAncestor :: ClassEnv -> String -> String -> String -> String
findLowestAncestor classEnv currentClass t1 t2 
    | t1 == t2 = t1 
    | otherwise = 
        let actualT1 = if t1 == "SELF_TYPE" then currentClass else t1
            actualT2 = if t2 == "SELF_TYPE" then currentClass else t2

            t1Path = createInheritancePath classEnv actualT1
            t2Path = createInheritancePath classEnv actualT2

            commonAncestors = [a | a <- t1Path, a `elem` t2Path]
        in case commonAncestors of
               (a:_) -> a
               []    -> error "isSubtype: no common ancestor"

calculateLowestAncestor :: String -> String -> TypeCheck String
calculateLowestAncestor t1 t2 = do
    env <- ask
    return $ findLowestAncestor (classEnv env) (currentClass env) t1 t2

validateMainMethod :: MethodEnv -> [String]
validateMainMethod mEnv = 
    case Map.lookup "Main" mEnv of
        Nothing -> ["Erro: classe Main não foi encontrada"]
        Just mainMethods ->
            case Map.lookup "main" mainMethods of
                Nothing -> ["Erro: método main não foi definido na classe Main"]
                Just (MethodSig formals _) ->
                    if null formals
                        then []
                        else ["Erro: o método main não deve ter parâmetros"]

checkMath :: (TypeInfo -> Expr TypeInfo -> Expr TypeInfo -> Expr TypeInfo) -> Posicao -> String -> Expr Posicao -> Expr Posicao -> TypeCheck (Expr TypeInfo)
checkMath mathNode pos operator e1 e2 = do
    typedE1 <- typecheckExpr e1
    typedE2 <- typecheckExpr e2

    let t1 = getExprType typedE1
    let t2 = getExprType typedE2

    if t1 /= "Int" || t2 /= "Int"
        then do
            reportErrors $ "Linha " ++ show (line pos) ++ ": ambos operandos do " ++ operator ++ " devem ser do tipo Int, mas eram do tipo " ++ t1 ++ " e " ++ t2
            return (mathNode (pos,"Int") typedE1 typedE2)

        else return (mathNode (pos,"Int") typedE1 typedE2)

checkComparison :: Posicao -> (TypeInfo -> Expr TypeInfo -> Expr TypeInfo -> Expr TypeInfo) -> Expr Posicao -> Expr Posicao -> TypeCheck (Expr TypeInfo) 
checkComparison pos constructor e1 e2 = do
    typedE1 <- typecheckExpr e1
    typedE2 <- typecheckExpr e2

    let t1 = getExprType typedE1
    let t2 = getExprType typedE2

    if t1 /= "Int" || t2 /= "Int"
        then do 
            reportErrors $ "Linha " ++ show (line pos) ++ ": Erro de comparação: " ++ t1 ++ " e " ++ t2
            return (constructor (pos, "Bool") typedE1 typedE2)

        else return (constructor (pos, "Bool") typedE1 typedE2)

typecheckExpr :: Expr Posicao -> TypeCheck (Expr TypeInfo)
typecheckExpr (ConstInt pos val ) = return (ConstInt (pos, "Int") val)
typecheckExpr (ConstStr pos str)  = return (ConstStr (pos, "String") str)
typecheckExpr (BoolConst pos val) = return (BoolConst (pos, "Bool") val)

typecheckExpr (ConstId pos varName) = do
    if varName == "self"
        then return (ConstId(pos,"SELF_TYPE") varName)
        else do
            env <- asks objectEnv
            case Map.lookup varName env of
                Just t -> return (ConstId(pos,t) varName)
                Nothing -> do
                    reportErrors $ "Linha " ++ show (line pos) ++ ": identificador desconhecido " ++ varName
                    return (ConstId(pos,"Object") varName)

typecheckExpr (Assign pos varName expr) = do
    env <- ask

    let declaredType = Map.findWithDefault "Object" varName (objectEnv env)
    if Map.notMember varName (objectEnv env)
        then reportErrors $ "Linha " ++ show (line pos) ++ ": variável desconhecida " ++ varName
        else return ()
    typedExpr <- typecheckExpr expr
    let exprType = getExprType typedExpr
    isValid <- assertSubtype exprType declaredType

    if not isValid
        then reportErrors $ "Linha " ++ show (line pos) ++ ": Erro de tipo - Não é possível atribuir " ++ exprType ++ " para uma variável do tipo " ++ declaredType
        else return()
    return (Assign (pos, exprType) varName typedExpr)

typecheckExpr (MethodCall pos caller methodName args) = do
    typedCaller<- typecheckExpr caller
    typedArgs <- mapM typecheckExpr args
    let callerType = getExprType typedCaller
    let argTypes = map getExprType typedArgs
    env <- ask

    let lookupClass = if callerType == "SELF_TYPE" then currentClass env else callerType
    
    case findMethod (classEnv env) (methodEnv env) lookupClass methodName of
        Nothing -> do
            reportErrors $ "Linha " ++ ": chamada a um método indefinido " ++ methodName ++ " no tipo " ++ lookupClass
            return (MethodCall(pos,"Object") typedCaller methodName typedArgs)

        Just (MethodSig formalTypes declaredReturnType) -> do
            if length args /= length formalTypes
                then do
                    reportErrors $ "Linha " ++ show (line pos) ++ ": O método " ++ methodName ++ " esperava " ++ show (length formalTypes) ++ " argumentos, mas recebeu " ++ show (length args) 
                    return (MethodCall(pos,"Object") typedCaller methodName typedArgs)
                else do

                    zipWithM_(\actual formal -> do
                        isValid <- assertSubtype actual formal
                        if not isValid
                            then reportErrors $ "Linha " ++ show (line pos) ++ ": o tipo do argumento é " ++ show actual ++ " mas o tipo esperado era " ++ formal
                            else return()
                            ) argTypes formalTypes

                    let finalRetType = if declaredReturnType == "SELF_TYPE"
                                      then callerType
                                      else declaredReturnType 

                    return (MethodCall (pos,finalRetType) typedCaller methodName typedArgs)
                    
                    

                
typecheckExpr (MethodCallAt pos caller staticType methodName args) = do
    typedCaller <- typecheckExpr caller
    typedArgs <- mapM typecheckExpr args
    let argTypes = map getExprType typedArgs
    let callerType = getExprType typedCaller

    isValidCast <- assertSubtype callerType staticType
    if not isValidCast
        then do
            reportErrors $ "Linha " ++ show (line pos) ++ ": Tipo à esquerda do @ (" ++ callerType ++ ") deve conformar ao tipo à direita do @ (" ++ staticType ++ ")"
            return (MethodCallAt(pos,"Object") typedCaller staticType methodName typedArgs)
        else do
            env <- ask
            
            case findMethod (classEnv env) (methodEnv env) staticType methodName of
                Nothing -> do
                    reportErrors $ "Linha " ++ show (line pos) ++ ": O método " ++ methodName ++ " não foi definido na classe " ++ staticType
                    return (MethodCallAt(pos,"Object") typedCaller staticType methodName typedArgs)

                Just (MethodSig formalTypes declaredReturnType) -> do
                    
                    if length formalTypes /= length args
                        then do
                            reportErrors $ "Linha " ++ show (line pos) ++ ": O método " ++ methodName ++ " esperava " ++ show (length formalTypes) ++ " mas recebeu " ++ show (length args)
                            return (MethodCallAt(pos,"Object") typedCaller staticType methodName typedArgs)
                        else do
                            zipWithM_ (\actual formal -> do
                                isValidArg <- assertSubtype actual formal
                                if not isValidArg
                                    then reportErrors $ "Linha " ++ show (line pos) ++ ": O tipo do argumento (" ++ actual ++ ")" ++ " não conforma ao esperado (" ++ formal ++ ")"
                                    else return ()
                                        ) argTypes formalTypes

                            let finalRetType = if declaredReturnType == "SELF_TYPE"
                                then callerType
                                else declaredReturnType
 
                            return (MethodCallAt (pos,finalRetType) typedCaller staticType methodName typedArgs)
                           


    
typecheckExpr (If pos cond branch_then branch_else) = do
    typedCond <- typecheckExpr cond
    let condType = getExprType typedCond

    if condType /= "Bool"
        then reportErrors $ "Linha " ++ show (line pos) ++ ": A condição do 'if' deve ser booleana, mas recebeu " ++ condType
        else return ()

    typedThen <- typecheckExpr branch_then
    typedElse <- typecheckExpr branch_else

    let thenType = getExprType typedThen
    let elseType = getExprType typedElse

    lcaType <- calculateLowestAncestor thenType elseType

    return (If (pos,lcaType) typedCond typedThen typedElse)
                

typecheckExpr (Let pos bindings body) = do
    let processBindings [] = do
            typedBody <- typecheckExpr body
            return (typedBody, getExprType typedBody,[])
        processBindings ((LetBinding bindPos varName varType inExpr) : rest) = do
            typedInit <- case inExpr of
                Just expr -> do
                    typedExpr <- typecheckExpr expr
                    let exprType = getExprType typedExpr
                    isValid <- assertSubtype exprType varType
                    if not isValid
                        then reportErrors $ "Linha " ++ show bindPos ++ ": o tipo da expressão " ++ exprType ++ " não é do tipo esperado, " ++ varType
                        else return ()

                    return (Just typedExpr)

                Nothing -> return Nothing

            (typedBody, bodyType, typedBindings) <-
                tempLocalVar varName varType (processBindings rest)
            return (typedBody, bodyType, LetBinding (bindPos, varType) varName varType typedInit : typedBindings)

    (typedBody, bodyType, typedBindings) <- processBindings bindings
    return (Let (pos, bodyType) typedBindings typedBody)

typecheckExpr (Block pos exprs) = do
    types <- mapM typecheckExpr exprs
    let blockType = getExprType (last types)
    return (Block (pos, blockType) types)

typecheckExpr (Case pos testExpr branches) = do
    typedTest <- typecheckExpr testExpr
    let declaredTypes = map(\(CaseStructure _ _ t _) -> t) branches
    if length (nub declaredTypes) /= length declaredTypes
        then reportErrors $ "Linha " ++ show (line pos) ++ ": Tipos duplicados em branches do case"
        else return ()

    let typecheckBranch (CaseStructure branchPos varName varType body) = do
            typedBody <- tempLocalVar varName varType (typecheckExpr body)
            return (CaseStructure (branchPos, varType) varName varType typedBody)

    typedBranches <- mapM typecheckBranch branches

    let branchTypes = map (\(CaseStructure _ _ _ b) -> getExprType b) typedBranches
    lcaType <- case branchTypes of
        []      -> error "case expression has no branches"
        (t:ts) -> foldM calculateLowestAncestor t ts

    return (Case (pos, lcaType) typedTest typedBranches)


typecheckExpr (While pos cond body) = do
    typedCond <- typecheckExpr cond
    typedBody <- typecheckExpr body
    let condType = getExprType typedCond

    if condType /= "Bool"
        then reportErrors $ "Linha " ++ show (line pos) ++ ": a condição do while deveria ser um Bool, mas foi " ++ condType
        else return ()

    return (While(pos,"Object") typedCond typedBody)

  
typecheckExpr (Add pos e1 e2) = checkMath Add pos "+" e1 e2
typecheckExpr (Sub pos e1 e2) = checkMath Sub pos "-" e1 e2
typecheckExpr (Mult pos e1 e2) = checkMath Mult pos "*" e1 e2
typecheckExpr (Div pos e1 e2) = checkMath Div pos "/" e1 e2

typecheckExpr (Lt pos e1 e2) = checkComparison pos Lt e1 e2
typecheckExpr (Le pos e1 e2) = checkComparison pos Le e1 e2

typecheckExpr (Eq pos e1 e2) = do
    typed1 <- typecheckExpr e1
    typed2 <- typecheckExpr e2
    let t1 = getExprType typed1
    let t2 = getExprType typed2

    let isBasicType t = t `elem` ["Int", "String", "Bool"]

    if (isBasicType t1 || isBasicType t2) && (t1 /= t2)
        then do
            reportErrors $ "Linha " ++ show (line pos) ++ ": Não é possível comparar " ++ t1 ++ " com " ++ t2
            return (Eq(pos,"Bool") typed1 typed2)

        else return (Eq(pos,"Bool") typed1 typed2)

typecheckExpr (IsVoid pos expr) = do
    typedExpr <- typecheckExpr expr
    return (IsVoid(pos,"Bool") typedExpr)

typecheckExpr (New pos typeName) = do
    return (New (pos, typeName) typeName)

typecheckExpr (Complement pos expr) = do
    typedExpr <- typecheckExpr expr
    let t = getExprType typedExpr

    if t /= "Int"
        then do
            reportErrors $ "Linha " ++ show (line pos) ++ ": O operando de ~ deve ser um Int, mas foi um " ++ t
            return (Complement(pos, "Int") typedExpr)

        else return (Complement(pos,"Int") typedExpr)

typecheckExpr (Neg pos expr) = do
    typedExpr <- typecheckExpr expr
    let t = getExprType typedExpr

    if t /= "Int"
        then do
            reportErrors $ "Linha " ++ show (line pos) ++ ": O operando da negação deve ser um Int, mas foi um " ++ t
            return (Neg (pos, "Int") typedExpr)

        else return (Neg (pos,"Int") typedExpr)
    

typecheckFeature :: ClassEnv -> MethodEnv -> AttrEnv -> String -> Feature Posicao -> TypeCheck (Feature TypeInfo)

typecheckFeature cEnv mEnv aEnv className (Method pos methodName formals returnType body) = do
    let formalsList = map (\(Formal _ name t) -> (name, t)) formals
        typedFormals = map (\(Formal fpos name t) -> Formal (fpos, t) name t) formals

    typedBody <- local (\env -> env {objectEnv = Map.union (Map.fromList formalsList) (objectEnv env) }) $ do
        typedBody <- typecheckExpr body
        let bodyType = getExprType typedBody

        let expectedType = if returnType == "SELF_TYPE" then className else returnType
        let actualType = if bodyType == "SELF_TYPE" then className else bodyType
        isValidReturn <- assertSubtype actualType expectedType
        if not isValidReturn
            then reportErrors $ "Linha " ++ show (line pos) ++ ": Tipo de retorno do método " ++ methodName ++ " não conforma ao declarado (" ++ returnType ++ ")"
            else return ()

        return typedBody

    return (Method (pos, returnType) methodName typedFormals returnType typedBody)

typecheckFeature cEnv mEnv aEnv _className (Attribute pos attrName attrType initExpr) = do
    typedInit <- case initExpr of
        Just expr -> do
            typedExpr <- typecheckExpr expr
            let initType = getExprType typedExpr

            isValid <- assertSubtype initType attrType
            if not isValid
                then do
                    reportErrors $ "Linha " ++ show (line pos) ++ ": Tipo da inicialização do atributo " ++ attrName ++ " (" ++ initType ++ ")" ++ " não conforma a " ++ attrType
                else return ()

            return (Just typedExpr)

        Nothing -> return Nothing

    return (Attribute (pos, attrType) attrName attrType typedInit)



wrapPass2 :: [Class Posicao] -> ClassEnv -> MethodEnv -> AttrEnv -> [String] -> Either [String] [Class TypeInfo]
wrapPass2 ast cEnv mEnv aEnv pass1Errors =
    let initialEnv = Env {
        classEnv = cEnv,
        methodEnv = mEnv,
        objectEnv = Map.singleton "self" "SELF_TYPE",
        currentClass = "Object"
    }
        typecheckClass (Class pos className parent features) = do
            typedFeatures <- local (\env -> env {currentClass = className}) $

                local (\env -> env {objectEnv = Map.union (Map.findWithDefault Map.empty className aEnv) (objectEnv env)}) $
                    mapM (typecheckFeature cEnv mEnv aEnv className) features

            return (Class (pos, className) className parent typedFeatures)

        typecheckAllClasses = mapM typecheckClass ast

        (typedAst, finalErrors) = runState (runReaderT typecheckAllClasses initialEnv) pass1Errors

    in if null finalErrors
        then Right typedAst
        else Left finalErrors

type TypedProgram = ([Class TypeInfo], ClassEnv, MethodEnv, AttrEnv)

semanticAnalysis :: [Class Posicao] -> Either [String] TypedProgram

semanticAnalysis ast =
    let (pass1Errors,cEnv,mEnv,aEnv) =  wrapPass1 ast
    in case wrapPass2 ast cEnv mEnv aEnv pass1Errors of
        Left errs -> Left errs
        Right typedAst -> Right (typedAst, cEnv, mEnv, aEnv)


                

                
                
                
                
                
                
                
                 
                   
                   
                        
                        
                        

    
