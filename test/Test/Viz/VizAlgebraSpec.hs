{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Arrange-Act-Assert and QuickCheck stewards for Sabela's Viz domain algebra.
Covers column roles, default/refit specs, row-filter parser round-trips,
collision-free join codegen, chart advice, and folded @/api/viz/source@ calls.
-}
module Test.Viz.VizAlgebraSpec (spec) where

import Data.Aeson (eitherDecodeFileStrict)
import Data.List (find, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec
import Test.QuickCheck

import Sabela.Api.Viz
import Sabela.Api.Viz.Advice
import Sabela.Api.Viz.Default
import Sabela.Api.Viz.Filter
import Sabela.Api.Viz.Join
import Sabela.Api.Viz.Role
import Sabela.Api.Viz.Source (ownership, specToSource)
import Sabela.Model (Notebook (..))
import Sabela.Server.Viz (vizSourceFor)

loadProfiles :: IO (Map Text [ColumnProfile])
loadProfiles = do
    res <- eitherDecodeFileStrict "tools/fixtures/visualize-profiles.json"
    case res of
        Left err -> fail ("failed to parse visualize-profiles.json: " <> err)
        Right m -> pure (M.map (map addType) m)
  where
    addType c = c{cpType = Just (if cpRaw c == "Text" then "nominal" else "quantitative")}

shelfLabel :: Text -> VizSpec -> Maybe Text
shelfLabel ch s = case lookup ch (vlChannels (vsBase s)) of
    Just es@(_ : _) -> Just (T.intercalate "+" (map fmt es))
    _ -> Nothing
  where
    fmt e = maybe (encField e) (\a -> a <> "(" <> encField e <> ")") (encAggregate e)

axesOf :: VizSpec -> (Maybe Text, Maybe Text, Maybe Text)
axesOf s = (vlMark (vsBase s), shelfLabel "x" s, shelfLabel "y" s)

colByName :: Text -> [ColumnProfile] -> ColumnProfile
colByName n cols = case find ((== n) . cpName) cols of
    Just c -> c
    Nothing -> error ("missing fixture column: " <> T.unpack n)

genIdent :: Gen Text
genIdent = do
    c <- elements (['a' .. 'z'] ++ ['_'])
    rest <- listOf (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "_'"))
    pure (T.pack (c : take 12 rest))

genFilterText :: Gen Text
genFilterText = do
    parts <-
        listOf1 $
            elements
                [ "World"
                , "Côte d\"Ivoire"
                , "a |> b"
                , ") (DT.col @\"x\""
                , "slash\\back"
                , "line1\nline2"
                , "a, b"
                , "tab\there"
                ]
    pure (T.concat (take 3 parts))

genActiveFilter :: Gen RowFilter
genActiveFilter =
    oneof
        [ FilterIn <$> genFilterText <*> listOf1 genFilterText
        , FilterNotIn <$> genFilterText <*> listOf1 genFilterText
        , do
            col <- genFilterText
            lo <- arbitrary :: Gen Double
            hi <- arbitrary :: Gen Double
            oneof
                [ pure (FilterRange col (Just lo) Nothing)
                , pure (FilterRange col Nothing (Just hi))
                , pure (FilterRange col (Just lo) (Just hi))
                ]
        ]

data JoinCase = JoinCase !Text !Text ![Text] ![Text] ![(Text, Text)]
    deriving (Show)

genJoinCase :: Gen JoinCase
genJoinCase = do
    lTbl <- elements ["gdp", "orders", "alpha"]
    rTbl <- elements ["population", "items", "beta"]
    pool <-
        elements
            [ ["id", "Value", "Country", "Year", "Value_gdp", "Code"]
            , ["a", "b", "c", "d", "a_orders", "b_items"]
            ]
    lNames <- nub <$> sublistOf pool
    rNames <- nub <$> sublistOf pool
    let lFinal = if null lNames then ["id", "Value"] else lNames
        rFinal = if null rNames then ["id", "Value"] else rNames
    kCount <- chooseInt (1, min 2 (min (length lFinal) (length rFinal)))
    let ks =
            [ (a, b)
            | (a, b) <- take kCount (zip lFinal rFinal)
            , a == b || not (b `elem` lFinal && a `elem` rFinal)
            ]
        ks' = if null ks then [(head' lFinal, head' rFinal)] else ks
    pure (JoinCase lTbl rTbl lFinal rFinal ks')
  where
    head' (x : _) = x
    head' [] = "k"

mkCol :: Text -> ColumnProfile
mkCol n = ColumnProfile n "Text" (Just "nominal") (Just 10) 0 10 10 []

enc :: Text -> Enc
enc f = Enc f Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

applyRenames :: [(Text, Text)] -> [Text] -> [Text]
applyRenames rens = map (\n -> fromMaybe n (lookup n rens))

spec :: Spec
spec = beforeAll loadProfiles $ do
    describe "Sabela.Api.Viz.Role (AAA)" $ do
        it "classifies constant, time, and identifier columns from real profiles" $ \ps -> do
            let ag = ps M.! "us_ag_exports"
                gdp = ps M.! "gdp"
                states = ps M.! "usa_states"

            let roles =
                    ( columnRole (colByName "category" ag)
                    , columnRole (colByName "Year" gdp)
                    , columnRole (colByName "Rank" states)
                    , aggregatesFor (Just (colByName "Country Name" gdp))
                    )

            roles `shouldBe` (RoleConstant, RoleTime, RoleIdentifier, ["", "count"])

        it
            "maps component columns across tables via role affinity without reusing taken ones"
            $ \ps -> do
                let gdp = ps M.! "gdp"
                    states = ps M.! "usa_states"
                    ag = ps M.! "us_ag_exports"
                    pop = ps M.! "population"

                let pick from tbl used need =
                        cpName <$> pickLike (Just (colByName from gdp)) tbl (S.fromList used) need
                    picks =
                        ( pick "Year" states [] Nothing
                        , pick "Value" ag ["state"] (Just KindNumber)
                        , pick "Value" states ["Population"] (Just KindNumber)
                        , pick "Value" pop ["Value"] Nothing
                        )

                picks `shouldBe` (Just "State", Just "total exports", Nothing, Just "Year")

    describe "Sabela.Api.Viz.Default (AAA)" $ do
        it "proposes expected default axes across real dataset profiles" $ \ps -> do
            let tables = ["us_ag_exports", "usa_states", "arrests", "gdp", "population", "states"]

            let got = map (\t -> axesOf (defaultSpecFor (ps M.! t) Nothing [])) tables

            got
                `shouldBe` [ (Just "bar", Just "state", Just "total exports")
                           , (Just "bar", Just "State", Just "Population")
                           , (Just "bar", Just "rownames", Just "Assault")
                           , (Just "line", Just "Year", Just "sum(Value)")
                           , (Just "line", Just "Year", Just "sum(Value)")
                           , (Just "bar", Just "State", Just "count(*)")
                           ]

        it "refits scatter and pie marks while preserving user-placed shelves" $ \ps -> do
            let agCols = ps M.! "us_ag_exports"
                agSpec = defaultSpecFor agCols Nothing []
                allKeys = S.fromList shelfKeys
                placed =
                    agSpec
                        { vsBase =
                            (vsBase agSpec){vlChannels = [("x", [enc "state"]), ("y", [enc "beef"])]}
                        }

            let scatter = refitForMark agSpec "point" agCols allKeys
                pie = refitForMark agSpec "arc" agCols allKeys
                kept = refitForMark placed "point" agCols (S.singleton "x")
                gdpScatter =
                    refitForMark
                        (defaultSpecFor (ps M.! "gdp") Nothing [])
                        "point"
                        (ps M.! "gdp")
                        allKeys

            (shelfLabel "x" scatter, shelfLabel "y" scatter, shelfLabel "tooltip" scatter)
                `shouldBe` (Just "total exports", Just "total fruits", Just "state")
            (shelfLabel "color" pie, shelfLabel "theta" pie)
                `shouldBe` (Just "state", Just "sum(total exports)")
            (shelfLabel "x" kept, shelfLabel "y" kept)
                `shouldBe` (Just "total exports", Just "beef")
            shelfLabel "y" gdpScatter `shouldBe` Just "Value"

    describe "Sabela.Api.Viz.Join (AAA & Property)" $ do
        it "guesses cross-case keys and writes table-suffixed collision-free renames" $ \ps -> do
            let req =
                    JoinPlanRequest
                        "gdp"
                        "population"
                        (ps M.! "gdp")
                        (ps M.! "population")
                        [("Country Code", "Country Code"), ("Year", "Year")]
                        InnerJoin
                        "joined"

            let guessed = guessJoinKeys (ps M.! "us_ag_exports") (ps M.! "usa_states")
                keyRename =
                    joinRightRenames
                        "us_ag_exports"
                        "usa_states"
                        (ps M.! "us_ag_exports")
                        (ps M.! "usa_states")
                        [("state", "State")]
                res = planJoin req

            guessed `shouldBe` [("state", "State")]
            keyRename `shouldBe` [("State", "state")]
            jpLeftRenames res
                `shouldBe` [("Country Name", "Country Name_gdp"), ("Value", "Value_gdp")]
            jpRightRenames res
                `shouldBe` [("Country Name", "Country Name_population"), ("Value", "Value_population")]
            jpHeadlinePair res `shouldBe` ["Value_gdp", "Value_population"]
            T.isInfixOf "DT.innerJoin @'[\"Country Code\", \"Year\"]" (jpSource res)
                `shouldBe` True

        it "property: join renames always produce disjoint non-key output schemas" $ \_ ->
            property $
                forAll genJoinCase $ \(JoinCase lTbl rTbl lNames rNames ks) ->
                    let lCols = map mkCol lNames
                        rCols = map mkCol rNames
                        lRens = joinLeftRenames lTbl lCols rCols ks
                        rRens = joinRightRenames lTbl rTbl lCols rCols ks
                        lOut = applyRenames lRens lNames
                        rOut = applyRenames rRens rNames
                        keySet = S.fromList (map fst ks)
                        lNonKey = filter (not . (`S.member` keySet)) lOut
                        rNonKey = filter (not . (`S.member` keySet)) rOut
                     in length (nub lOut) == length lOut
                            && length (nub rOut) == length rOut
                            && S.disjoint (S.fromList lNonKey) (S.fromList rNonKey)

    describe "Sabela.Api.Viz.Filter & Folded vizSourceFor (AAA & Property)" $ do
        it
            "property: parseChartData . renderChartData round-trips arbitrary active filters"
            $ \_ ->
                property $
                    forAll ((,) <$> genIdent <*> listOf genActiveFilter) $ \(base, fs) ->
                        let expr = FilteredBinding base fs
                         in parseChartData (renderChartData expr) === expr

        it
            "folds default spec, filtered data, advice, and canonical ownership into vizSourceFor"
            $ \ps -> do
                let gdp = ps M.! "gdp"
                    req =
                        VizSourceRequest
                            { vsrSpec = Nothing
                            , vsrData = Just "gdp"
                            , vsrCellId = Nothing
                            , vsrColumns = Just gdp
                            , vsrFilters = Just [FilterNotIn "Country Name" ["World"]]
                            , vsrTargetMark = Nothing
                            , vsrAutoKeys = Nothing
                            , vsrPair = Nothing
                            }

                let res = vizSourceFor (Notebook "t.md" []) req
                    Just resolved = vsSpec res

                axesOf resolved `shouldBe` (Just "line", Just "Year", Just "sum(Value)")
                vsParsedData res
                    `shouldBe` Just (FilteredBinding "gdp" [FilterNotIn "Country Name" ["World"]])
                ownership resolved (vsSource res) `shouldBe` OwnCanonical
                map caKind (vsAdvice res) `shouldContain` ["aggregate"]
                vsSource res `shouldBe` specToSource (vsDataExpr res) resolved
