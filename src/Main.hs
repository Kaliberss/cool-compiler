module Main where
import System.Environment (getArgs)
import qualified Data.Text.Lazy as TL
import Lexer (lexer)
import Parser (parseProgram)
import Semantic (semanticAnalysis)
import qualified Gen
import AST(Program(..))
import Text.Megaparsec (parse, eof)
import Text.Show.Pretty (pPrint)
import Utils(formatAllErrors)

filePipeline :: FilePath -> IO ()

filePipeline filepath = do
    code <- readFile filepath

    case lexer code of
        Left lexErr ->
            putStrLn $ "Erro no Lexer: " ++ show lexErr

        Right tokens ->
            case parse (parseProgram <* eof) filepath tokens of
                Left parseErr -> putStrLn $ formatAllErrors parseErr
                Right (Program ast)     -> do
                  case semanticAnalysis ast of
                    Left semanticErrors -> do
                        putStrLn "Erros semânticos:"
                        mapM_ (\err -> putStrLn ("-" ++ err)) semanticErrors

                    Right (typedAst, cEnv, mEnv, aEnv) -> do
                        putStrLn "Análise semântica completa! Programa válido."
                        let ll = TL.unpack (Gen.generateIR typedAst cEnv mEnv aEnv)
                        writeFile (filepath ++ ".ll") ll
                   

main :: IO()

main = do
    args <- getArgs
    case args of
        [filename] -> filePipeline filename
        _ -> putStrLn "Uso: test <src.cl>"
