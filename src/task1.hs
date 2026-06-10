--------------------------------------------------------------------------------
-- FLP Project 1
-- File: task1.hs
-- Description: Implementation of the task 1 solver.

-- Author: Jakub Šediba (xsedib00)
-- Email: xsedib00@stud.fit.vutbr.cz
-- Year: 2025
--------------------------------------------------------------------------------

module Task1 where

import Data.List (elemIndices, isPrefixOf)      -- For input file parsing

import Tree                                     -- To store and create the tree
import Misc (splitAtChar, separateByChar)       -- For string splitting

type IndentedLine = (Int, String)               -- Type for the indented lines, to track depth levels of tree nodes/leaves

-- Parse the input file content string into a list of indented lines for future processing.
contentToIndentedLines :: String -> [IndentedLine]
contentToIndentedLines = map lineToIndentedLine . lines
    where lineToIndentedLine [] = (0, [])
          lineToIndentedLine (x:xs)
            | x == ' '  = let (i, l) = lineToIndentedLine xs in (i+1, l)        -- Removing leading spaces and counting them for indent level.
                                                                                -- The indent level will be 2x actual depth, but it doesn't matter. 
            | otherwise = (0, x:xs)                                             -- If there is no leading spaces, indentation is 0.

-- Split the list of indented lines into two parts: left and right subtrees. Uses the indent level to determine which lines belong to which subtree.
splitIndentedLines :: [IndentedLine] -> Int -> ([IndentedLine], [IndentedLine])
splitIndentedLines [] _ = ([], [])
splitIndentedLines lineList indent = 
    let idxs = elemIndices indent . map fst $ lineList in                       -- Get indexes of the lines with indent level we're looking for.
        case idxs of
            (_:i2:_) -> splitAt i2 lineList                                     -- If there are at least two lines with the desired level, split the list at the second one.
            _         -> (lineList, [])

-- Create a tree from a list of indented lines.
treeFromIndentedLines :: [IndentedLine] -> Tree
treeFromIndentedLines [] = EmptyTree
treeFromIndentedLines ((i,l):xs)
        -- If the first line starts with "Node: ", parse it to get column index and threshold to create a node.
        | "Node: " `isPrefixOf` l = let (idx, n) = splitAtChar ',' (drop 6 l) in
                                        Node (read idx) (read n) (treeFromIndentedLines leftSub) (treeFromIndentedLines rightSub)
        -- If the first line starts with "Leaf: ", parse it to get the class label to create a leaf.
        
        | "Leaf: " `isPrefixOf` l   = Leaf (drop 6 l)
        
        -- Otherwise the input is invalid, return an empty tree.
        | otherwise                 = EmptyTree
    where (leftSub, rightSub) = splitIndentedLines xs (i+2)             -- Split the remaining lines into left and right subtrees based on the indent level +2 (because we use two spaces for indents).

-- Create a tree from the file content string.
treeFromFileContent :: String -> Tree
treeFromFileContent = treeFromIndentedLines . contentToIndentedLines    -- First parse the content string into indented lines, then create the tree from them.

-- Convert the content string of the data file into a list of data for specific entries.
-- The result is list (all entries) of lists (each entry) of Floats (data points).
contentToDataPoints :: String -> [[Float]]
contentToDataPoints = map (map read . separateByChar ',') . lines       -- Split the content string into lines, then split each line by commas and read the values as Floats.

-- Find the class for a specific data point in the tree.
findClass :: Tree -> [Float] -> String
findClass EmptyTree _ = error "Empty tree"      -- If the tree file was invalid, we may get an EmptyTree and can't classify.
findClass (Leaf c) _ = c                        -- If a leaf is reached, return the class label.
findClass (Node i n left right) vals
    | (vals !! i ) <= n = findClass left vals   -- Compare the datapoint in the column this node splits at with the threshold. LTE goes left.
    | otherwise         = findClass right vals  -- GT goes right.

-- Find the classes for all data points in the list using the tree.
findClasses :: Tree -> [[Float]] -> [String]
findClasses _ [] = []
findClasses t v = map (findClass t) v           -- For each data point, find the class using the tree.

-- Main function to solve task 1.
solveTask1 :: FilePath -> FilePath -> IO ()
solveTask1 treePath dataPath = do
    treeFileContent <- readFile treePath        -- Read the content of the tree file (second cli argument).
    dataFileContent <- readFile dataPath        -- Read the content of the data file (third cli argument).

    -- Build the tree, parse the data and use these to classify the entries.
    let classes = findClasses (treeFromFileContent treeFileContent) (contentToDataPoints dataFileContent)

    mapM_ putStrLn classes                      -- Print the class of each entry to stdout.
