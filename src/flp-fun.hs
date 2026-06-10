--------------------------------------------------------------------------------
-- FLP Project 1
-- File: flp-fun.hs
-- Description: Implementation of the main starting point.

-- Author: Jakub Šediba (xsedib00)
-- Email: xsedib00@stud.fit.vutbr.cz
-- Year: 2025
--------------------------------------------------------------------------------

import System.Environment (getArgs)     -- To get args from command line
import System.IO (hPutStrLn, stderr)    -- To print error messages

import Task1 (solveTask1)               -- To solve task 1
import Task2 (solveTask2)               -- To solve task 2

main :: IO ()
main = do 
    args <- getArgs                     -- Get command line arguments
    case args of
        ["-1", treePath, dataPath]  -> solveTask1 treePath dataPath     -- if the first arg is -1 start solving task 1
        ["-2", dataPath]            -> solveTask2 dataPath              -- if the first arg is -2 start solving task 2
        _                           -> hPutStrLn stderr "Incorrect arguments, use `flp-fun -1 <tree file path> <data file path>` or `flp-fun -2 <data file path>`" 
        