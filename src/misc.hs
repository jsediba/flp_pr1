--------------------------------------------------------------------------------
-- FLP Project 1
-- File: misc.hs
-- Description: Implementation of the functions shared between task 1 and task 2.

-- Author: Jakub Šediba (xsedib00)
-- Email: xsedib00@stud.fit.vutbr.cz
-- Year: 2025
--------------------------------------------------------------------------------

module Misc where

-- Split string into two parts at the first occurrence of a character.
-- The specific character used for splitting is not included in either of the resulting strings.
splitAtChar :: Char -> String -> (String,String)
splitAtChar _ [] = ([],[])
splitAtChar c (x:xs)
    | x == c = ([], xs)
    | otherwise = let (left,right) = splitAtChar c xs in (x:left,right)


-- Split string into a list of strings by a character.
-- The character used for splitting will not be included in any of the resulting strings.
separateByChar :: Char -> String -> [String]
separateByChar _ [] = []
separateByChar c (x:xs)
    | x == c = separateByChar c xs
    | otherwise = let (ys,zs) = splitAtChar c (x:xs) in ys : separateByChar c zs
