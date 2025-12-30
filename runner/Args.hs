module Args where

import System.Console.GetOpt
import Data.Maybe
import System.IO (hPutStrLn, stderr)
import System.Exit (exitSuccess)

data Args = Args {
    help :: Bool,
    file :: Maybe FilePath
} deriving (Show, Eq)

defaultOptions :: Args
defaultOptions = Args {
    help = False,
    file = Nothing
}

options :: [OptDescr (Args -> Args)]
options =
    [
        Option ['f'] ["file"] (ReqArg (\ f opts -> opts { file = Just f }) "FILE") "The FILE that is be executed",
        Option ['h'] ["help"] (NoArg (\ opts -> opts {help = True})) "Display the help menu"
    ]

parse :: [String] -> IO (Args, [String])
parse argv =
    case getOpt Permute options argv of
        (o, n, []) -> do
            if "-h" `elem` argv
                then do
                    hPutStrLn stderr (usageInfo header options)
                    exitSuccess
                else do
                    return (foldl (flip id) defaultOptions o, n)
        (_, _, errs) -> ioError (userError (concat errs ++ usageInfo header options))
    where header = "Usage: runner [...options]"