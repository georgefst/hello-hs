{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Language.Haskell.TH (stringE)

main :: IO ()
-- main = putStrLn "Hello, Haskell!"
main = putStrLn $(stringE $ "Hello, Haskell!")
