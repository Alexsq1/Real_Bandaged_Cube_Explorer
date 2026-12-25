module Main where

--import InputAndSolve
import StoreKorfHeuristics
--import HeuristicsProfile


main :: IO ()
main = do
    putStrLn "Wellcome to Real Bandaged Cube Explorer!"

    let d = 5
    genPDBsIfMissing d
    --InputAndSolve.inputAndSolve d
