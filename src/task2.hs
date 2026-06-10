--------------------------------------------------------------------------------
-- FLP Project 1
-- File: task2.hs
-- Description: Implementation of the task 2 solver.

-- Author: Jakub Šediba (xsedib00)
-- Email: xsedib00@stud.fit.vutbr.cz
-- Year: 2025
--------------------------------------------------------------------------------

module Task2 where

import Tree                         -- To store and create the tree
import Misc (separateByChar)        -- For string splitting

-- For Vector operations. Mainly to split the loaded dataset efficiently, but I ended up using it almost everywhere in place of lists.
import qualified Data.Vector as V
import Data.Vector (Vector)

-- Because V.Unique is not a part of the standard library, I had to implement my own function to get unique elements from a vector.
import Data.List (nub)

-- Types to store the loaded dataset.
-- Each entry is a touple of a vector of floats (data points) and a class label.
type DatasetEntry = (Vector Float, String)
-- The dataset is a vector of dataset entries.
type Dataset = Vector DatasetEntry

-- To make the code more readable. cls gets the class of a dataset entry and vls gets the vector of data points.
cls :: DatasetEntry -> String
cls = snd

vls :: DatasetEntry -> Vector Float
vls = fst

-- Convert the content string of the dataset file into a dataset.
contentToDataset :: String -> Dataset
contentToDataset = V.fromList . map lineToDatasetEntry . lines                                                      -- Split the content string into lines, then parse each line into a dataset entry and convert the list to a vector.                   
    where lineToDatasetEntry l = let list = separateByChar ',' l in (V.fromList (map read (init list)), last list)  -- Split the line by commas, the last element is the class, the other elements are values.

-- Get the unique elements from a vector.
getUniqueVectorElements :: (Eq a) => Vector a -> Vector a
getUniqueVectorElements = V.fromList . nub . V.toList   -- Convert the vector to a list, remove duplicates using nub, and convert it back to a vector.

-- Count the number of occurences of each class in a dataset
countClasses :: Dataset -> Vector (String, Int)
countClasses dataset = 
    let uniqueClasses = getUniqueVectorElements . V.map cls $ dataset               -- Get class of each entry and remove duplicates.
    in V.map (\x -> (x, V.length (V.filter ((==) x . cls) dataset))) uniqueClasses  -- Count the number of occurences of each class in the dataset.

-- Calculating the weighted Gini index for a dataset split into two parts.
calculateGiniIndex :: (Dataset, Dataset) -> Float
calculateGiniIndex (left, right) = 
    let leftSize = fromIntegral (V.length left)                                                 -- Get the size of the left dataset.
        leftClsCnt = countClasses left                                                          -- Count the number of occurences of each class in the left dataset.
        leftClsProbs = V.map (\(_, cnt) -> fromIntegral cnt /  leftSize) leftClsCnt             -- Calculate the probability of each class in the left dataset.

        rightSize = fromIntegral (V.length right)                                               -- Get the size of the right dataset.
        rightClsCnt = countClasses right                                                        -- Count the number of occurences of each class in the right dataset.
        rightClsProbs = V.map (\(_, cnt) -> fromIntegral cnt / rightSize) rightClsCnt           -- Calculate the probability of each class in the right dataset.

        totalSize = leftSize + rightSize                                                        -- Get the total size of the dataset.

        leftGini = (1 - V.sum (V.map (\p -> p * p) leftClsProbs)) * (leftSize / totalSize)      -- Calculate the left part of the Weighted Gini Index of the dataset. (1 - SUM (class_probability^2)) * (left_dataset_size / total_dataset_size)
        rightGini = (1 - V.sum (V.map (\p -> p * p) rightClsProbs)) * (rightSize / totalSize)   -- Calculate the right part of the Weighted Gini Index of the dataset. (1 - SUM (class_probability^2)) * (right_dataset_size / total_dataset_size)
        
    in leftGini + rightGini                                                                     -- The final Weighted Gini Index is the sum of the left and right parts.

-- Split the dataset into two parts based on a column index and a threshold.
splitDataset :: Dataset -> Int -> Float -> (Dataset, Dataset)
splitDataset dataset index threshold =  V.partition (\(values, _) -> values V.! index <= threshold) dataset


-- The Split type made using newtype to allow for custom ordering. This type represents a split in the dataset.
-- The values represent: (column index, threshold, Weighted Gini Index, left dataset, right dataset)
newtype Split = Split (Int, Float, Float, Dataset, Dataset) deriving (Eq, Show)

-- Ordering instance for Split to allow for comparison based on the Weighted Gini Index.
instance Ord Split where
    compare (Split (_, _, g1, _, _)) (Split (_, _, g2, _, _)) = compare g1 g2

-- Get the unique values from a specific column in the dataset.
getValuesOnIndex :: Dataset -> Int -> Vector Float
getValuesOnIndex dataset index = getUniqueVectorElements . V.map (\(values, _) -> values V.! index) $ dataset

-- Find the best split for the dataset.
findBestSplit :: Dataset -> Split
findBestSplit dataset = 
    let colCnt = V.length (vls (V.head dataset))                        -- Get the number of columns in the dataset.
        -- Get all possible splits for the dataset as a vector of tuples (column index, threshold).
        allSplits = V.fromList [(index, threshold) | index <- [0.. colCnt - 1], threshold <- V.toList (getValuesOnIndex dataset index)]
        evaluatedSplits = V.map (\(index, threshold) -> 
            let (left, right) = splitDataset dataset index threshold
                gini = calculateGiniIndex (left, right)
            in Split (index, threshold, gini, left, right)) allSplits   -- Create Splits for each of the possible splits to calculate the Weighted Gini Index for each of them. 
    in V.minimum evaluatedSplits                                        -- Use the Split with the lowest Weighted Gini Index.

-- Create a tree from a dataset.
treeFromDataset :: Dataset -> Tree
treeFromDataset dataset
    | V.length dataset == 0                 = EmptyTree                         -- If the dataset is empty, return an empty tree.
    | V.length (countClasses dataset) == 1  = Leaf (cls (V.head dataset))       -- If there is only one class in the dataset, return a leaf with that class.
    | otherwise = 
        let Split (index, threshold, _, left, right) = findBestSplit dataset    -- If there are multiple classes in the dataset, find the best split.
        in Node index threshold (treeFromDataset left) (treeFromDataset right)  -- Create a node based on the best found split and recursively create the left and right subtrees.

-- Main function to solve task 2.
solveTask2 :: FilePath -> IO ()
solveTask2 datasetFile = do
    datasetContent <- readFile datasetFile                          -- Read the dataset file content.

    let tree = treeFromDataset (contentToDataset datasetContent)    -- Create the tree from the dataset.
    putStr (show tree)                                              -- Print the tree to stdout.
