module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import LayoutSpec (layoutTests)
import SceneSpec (sceneTests)

main :: IO ()
main = defaultMain (testGroup "animate" [layoutTests, sceneTests])
