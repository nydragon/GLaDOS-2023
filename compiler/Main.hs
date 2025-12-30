module Main where

import Parsing.Args (Args (file, outputFile), parse)
import Parsing.Ast (Expr (ExprList), parseExprList)
import Parsing.Cpt (parseTokenList)
import Parsing.Token (tokenizeFile)
import Parsing.TokenType ( Token )
import Compilation.Compile (compileProgram)

import Data.Maybe (fromMaybe)
import System.Environment (getArgs)

getFileName :: [String] -> Maybe FilePath -> String
getFileName [] b = fromMaybe "stdin" b
getFileName (x : _) _ = x

compileFile :: String -> String -> IO ()
compileFile filename outputFilePath = do
    -- Tokenize
    tokens <- tokenizeFile filename
    compile tokens outputFilePath

compile :: [Token] -> String -> IO ()
compile tokens outputFilePath = do
     -- Parse CPT
    let cpt = parseTokenList tokens

    -- Parse AST
    let ast = parseExprList cpt
    print ("Ast is : " ++ show ast)
    -- Compile
    let assembledProgram = compileProgram $ ExprList ast

    let content = concatMap show assembledProgram

    writeFile outputFilePath content

    return ()



main :: IO ()
main = do
    -- Parsing arguments
    (res, fls) <- getArgs >>= parse

    let fileName = getFileName fls (file res)
    let outputFilePath = fromMaybe "a.out" (outputFile res)

    compileFile fileName outputFilePath -- normal

    return ()
