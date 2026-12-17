module Main (main) where

import Test.Hspec (hspec)
import qualified Test.WebDriverNetworkSpec as WebDriverNetworkSpec
import qualified Test.WebDriverSpec as WebDriverSpec

main :: IO ()
main = hspec $ do
    WebDriverSpec.spec
    WebDriverNetworkSpec.spec
