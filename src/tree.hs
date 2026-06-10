--------------------------------------------------------------------------------
-- FLP Project 1
-- File: tree.hs
-- Description: Implementation of the Tree data structure.

-- Author: Jakub Šediba (xsedib00)
-- Email: xsedib00@stud.fit.vutbr.cz
-- Year: 2025
--------------------------------------------------------------------------------

module Tree where

-- Type for the tree structure.
data Tree = Node Int Float Tree Tree | Leaf String | EmptyTree

-- Show instance for Tree to print it in the same way as in the example.
instance Show Tree where
    showsPrec _ x = printTree x 0 where
        printTree EmptyTree d = showString (replicate (2*d) ' ') . showString "EmptyTree\n"
        printTree (Leaf s) d =  showString (replicate (2*d) ' ') 
                                . showString "Leaf: " 
                                . showString s 
                                . showString "\n"
        printTree (Node i n l r) d =    showString (replicate (2*d) ' ') 
                                        . showString "Node: " 
                                        . shows i 
                                        . showString ", " 
                                        . shows n 
                                        . showString "\n" 
                                        . printTree l (d+1) 
                                        . printTree r (d+1)
