module Main (main) where

import Example (testExample)
import Properties (testProperties)
import Select (testSelect)
import Test.Tasty (defaultMain, testGroup)
import Unit (testUnit)

main :: IO ()
main =
  defaultMain $
    testGroup
      "randomized-median"
      [ testSelect
      , testUnit
      , testProperties
      , testExample
      ]
