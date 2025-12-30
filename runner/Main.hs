module Main where
import Parser.ReadFile (parseFile, stringToInstruction, convertToInstructions)
import Exec (executeFunc)
import Exec.InferType (initStack)
import System.Environment (getArgs)
import Args
import Data.Maybe

main :: IO ()
main = do
    -- Parsing arguments
    (res, fls) <- getArgs >>= parse
    
    let inputFile = fromMaybe "a.out" (file res)
    file <- parseFile inputFile

    print ("file is " ++ show file)

    let instr = convertToInstructions file

    executeFunc instr "main" initStack
    return ()