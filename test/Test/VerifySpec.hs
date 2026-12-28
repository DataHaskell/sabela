{-# LANGUAGE OverloadedStrings #-}

module Test.VerifySpec (spec) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Test.Hspec

import Sabela.Compiled (
    CompilePlan (..),
    VerifyMode (..),
    planCompiledModules,
    verifyDirective,
 )
import Sabela.Errors.Verify (
    VerifyReport (..),
    VerifyViolation (..),
    VerifyWarning (..),
    parseVerifyDiagnostics,
    parseVerifySpan,
    renderVerifyBannerHtml,
    renderVerifyViolationsHtml,
    verifyToCellErrors,
 )
import Sabela.Model (CellError (..))
import ScriptHs.Compiled (linePragmaTag)
import ScriptHs.Parser (CompileDirective (..))
import Test.CellFixture (mkCell)

spec :: Spec
spec = describe "DataFrame.Verify Sabela integration" $ do
    describe "verifyDirective & planCompiledModules" $ do
        it "recognizes -- verify and injects DataFrame.Verify plugin options" $ do
            let c = mkCell 1 "-- verify\nmoduleFoo :: Int\nmoduleFoo = 1"
            verifyDirective c `shouldBe` Just (VerifyDefault, CompileDefault)
            let plan = planCompiledModules (M.singleton 1 1) [c]
                mSrc = M.lookup "SabelaCompiled" (cpModules plan)
            mSrc `shouldSatisfy` maybe False (T.isInfixOf "-fplugin=DataFrame.Verify")
            mSrc `shouldSatisfy` maybe False (T.isInfixOf "-fplugin-opt=DataFrame.Verify:json")

        it "recognizes -- verify: CustomMod and -- verify-fp-exact" $ do
            let c1 = mkCell 1 "-- verify: Finance.Risk\nx = 1"
                c2 = mkCell 2 "-- verify-fp-exact: Sensor.Temp\ny = 2"
            verifyDirective c1 `shouldBe` Just (VerifyDefault, CompileNamed "Finance.Risk")
            verifyDirective c2 `shouldBe` Just (VerifyFpExact, CompileNamed "Sensor.Temp")
            let plan = planCompiledModules (M.fromList [(1, 1), (2, 2)]) [c2]
                mSrc = M.lookup "Sensor.Temp" (cpModules plan)
            mSrc `shouldSatisfy` maybe False (T.isInfixOf "-fplugin-opt=DataFrame.Verify:fp-exact")

        it "allows top-level [schema| ... |] declaration quasiquotes in -- verify cells" $ do
            let src =
                    T.unlines
                        [ "-- verify: VerifiedPayouts"
                        , "{-# LANGUAGE DataKinds #-}"
                        , "{-# LANGUAGE QuasiQuotes #-}"
                        , "import DataFrame.Verify"
                        , "[schema|"
                        , "Orders where"
                        , "  order_id  : Int    where order_id >= 1"
                        , "  gross_amt : Double where gross_amt > 0.0"
                        , "|]"
                        , "f x = x"
                        ]
                c = mkCell 1 src
                plan = planCompiledModules (M.singleton 1 1) [c]
            cpViolations plan `shouldBe` M.empty
            M.lookup "VerifiedPayouts" (cpModules plan)
                `shouldSatisfy` maybe False (T.isInfixOf "[schema|")

    describe "parseVerifyDiagnostics & verifyToCellErrors" $ do
        it "parses violations, dead-filter warnings, and verified badges from GHC output" $ do
            let tag3 = linePragmaTag 3
                raw =
                    T.unlines
                        [ "Some normal GHC line"
                        , "DATAFRAME_VERIFY_JSON:{\"kind\":\"warning\",\"function\":\"f\",\"span\":\""
                            <> tag3
                            <> ":8:5\",\"filter\":\"age < 18\",\"message\":\"filter is unsatisfiable (always returns 0 rows)\"}"
                        , "DATAFRAME_VERIFY_JSON:{\"kind\":\"violations\",\"violations\":[{\"function\":\"brokenMargin\",\"span\":\""
                            <> tag3
                            <> ":12:1\",\"schema\":\"PricedCatalog\",\"column\":\"margin_pct\",\"required\":\"margin_pct >= 0.0\",\"derived\":\"(net_price - unit_cost) / unit_cost\",\"note\":null,\"counterexample\":{\"unit_cost\":\"1.08\",\"net_price\":\"1.04\",\"margin_pct\":\"-0.04\"}}]}"
                        , "DATAFRAME_VERIFY_JSON:{\"kind\":\"verified\",\"functions\":[\"adjustClinicalDosing\"]}"
                        ]
                rep = parseVerifyDiagnostics raw
            length (vrViolations rep) `shouldBe` 1
            length (vrWarnings rep) `shouldBe` 1
            vrVerified rep `shouldBe` ["adjustClinicalDosing"]

            let (perErr, looseErr, perViol, looseViol) = verifyToCellErrors rep
            looseErr `shouldBe` []
            looseViol `shouldBe` []
            M.keys perViol `shouldBe` [3]
            case M.lookup 3 perErr of
                Just [ce] -> do
                    ceLine ce `shouldBe` Just 12
                    ceCol ce `shouldBe` Just 1
                    ceMessage ce `shouldSatisfy` T.isInfixOf "margin_pct >= 0.0"
                other -> expectationFailure ("unexpected cell errors: " <> show other)

        it "parses file:line:col spans cleanly" $ do
            let tag7 = linePragmaTag 7
            parseVerifySpan (tag7 <> ":42:9") `shouldBe` (Just 7, Just 42, Just 9)
            parseVerifySpan "External.hs:10:2" `shouldBe` (Nothing, Just 10, Just 2)
            parseVerifySpan "malformed" `shouldBe` (Nothing, Nothing, Nothing)

    describe "CSP-safe HTML rendering" $ do
        it "escapes HTML special characters and emits no <script> tags" $ do
            let v =
                    VerifyViolation
                        { vvFunction = "bad<script>"
                        , vvSpan = Nothing
                        , vvSchema = "Orders"
                        , vvColumn = "refund"
                        , vvRequired = "refund >= 0"
                        , vvDerived = Just "impute(refund, -5)"
                        , vvNote = Just "Check <input> & retry"
                        , vvCounterexample = [("merchant", "<img src=x>"), ("refund", "-5.0")]
                        }
                html = renderVerifyViolationsHtml [v]
            html `shouldSatisfy` (not . T.isInfixOf "<script>")
            html `shouldSatisfy` T.isInfixOf "&lt;script&gt;"
            html `shouldSatisfy` T.isInfixOf "&lt;img src=x&gt;"
            html `shouldSatisfy` T.isInfixOf "Adversarial counterexample row (Z3)"

        it "renders verified banner and dead-filter warnings" $ do
            let w = VerifyWarning "f" Nothing "age < 18" "always empty"
            case renderVerifyBannerHtml ["adjustClinicalDosing"] [w] of
                Nothing -> expectationFailure "expected banner html"
                Just html -> do
                    html `shouldSatisfy` T.isInfixOf "Verified by Z3"
                    html `shouldSatisfy` T.isInfixOf "adjustClinicalDosing"
                    html `shouldSatisfy` T.isInfixOf "Dead filter"
                    html `shouldSatisfy` (not . T.isInfixOf "<script>")
