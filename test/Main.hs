module Main (main) where

import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Test.AllSpecsA (allSpecsA)
import Test.AllSpecsB (allSpecsB)
import qualified Test.Core.CommandSpec as CoreCommandSpec
import qualified Test.Core.PolyglotSpec as CorePolyglotSpec
import Test.Hspec (hspec)
import qualified Test.Runtime.KernelSlotSpec as RuntimeKernelSlotSpec
import qualified Test.VerifySpec as VerifySpec
import qualified Test.Viz.VizAlgebraSpec as VizAlgebraSpec
import qualified Test.Web.RoutesAndSpineSpec as WebRoutesAndSpineSpec
import qualified Test.Web.SecuritySpec as WebSecuritySpec

main :: IO ()
main = do
    setLocaleEncoding utf8
    hspec $ do
        allSpecsA
        allSpecsB
        CoreCommandSpec.spec
        CorePolyglotSpec.spec
        RuntimeKernelSlotSpec.spec
        WebRoutesAndSpineSpec.spec
        WebSecuritySpec.spec
        VizAlgebraSpec.spec
        VerifySpec.spec
