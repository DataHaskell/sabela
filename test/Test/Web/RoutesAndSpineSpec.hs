{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Arrange-Act-Assert & QuickCheck stewards for the Phase 3 functional web
layer: 'NamedRoutes', 'ServerEnv' handles, 'LenientJSON' dirty-draft batching,
and 'EvNotebookSpine' O(spine) SSE payload budgets.
-}
module Test.Web.RoutesAndSpineSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Data.Aeson (decode, encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import qualified Data.Text as T
import Network.HTTP.Types (hContentType, methodGet, methodPost, status200)
import Network.Wai (
    Application,
    Request (..),
    RequestBodyLength (..),
    defaultRequest,
    responseToStream,
    setRequestBodyChunks,
 )
import Network.Wai.Internal (ResponseReceived (..))
import Sabela.Api (DraftBatch (..), DraftEntry (..))
import Sabela.Api.Viz.Join (
    JoinKind (..),
    JoinPlanRequest (..),
    JoinPlanResult (..),
 )
import Sabela.Api.Viz.Role (ColumnProfile (..))
import Sabela.Handlers (setupReactive)
import Sabela.Model (
    Cell (..),
    MimeType (..),
    Notebook (..),
    NotebookEvent (..),
    OutputItem (..),
    codeCell,
    lookupCell,
    notebookToSpine,
 )
import Sabela.Server (mkApp, mkAppFromEnv, newApp)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..))
import Sabela.State.NotebookStore (modifyNotebook, readNotebook)
import Sabela.Web.Env (KernelService (..), ServerEnv (..), mkServerEnv)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (choose, forAll, property)

callWai ::
    Application ->
    BS.ByteString ->
    [T.Text] ->
    LBS.ByteString ->
    IO (Int, LBS.ByteString)
callWai app method segs body = do
    chunksRef <- newIORef (LBS.toChunks body)
    let popChunk = atomicModifyIORef' chunksRef $ \case
            [] -> ([], BS.empty)
            (x : xs) -> (xs, x)
        req =
            setRequestBodyChunks popChunk $
                defaultRequest
                    { requestMethod = method
                    , pathInfo = segs
                    , requestHeaders = [(hContentType, "application/json")]
                    , requestBodyLength = KnownLength (fromIntegral (LBS.length body))
                    }
    outVar <- newEmptyMVar
    _ <- app req $ \res -> do
        let (st, _, withBody) = responseToStream res
        accRef <- newIORef mempty
        withBody $ \streamBody ->
            streamBody
                (\b -> atomicModifyIORef' accRef (\acc -> (acc <> b, ())))
                (pure ())
        built <- Builder.toLazyByteString <$> readIORef accRef
        putMVar outVar (fromEnum st, built)
        pure ResponseReceived
    takeMVar outVar

mkWebFixture :: IO (App, ServerEnv, Application)
mkWebFixture = do
    app <- newApp "." Set.empty Nothing Nothing []
    modifyNotebook (appNotebook app) $ \nb ->
        nb
            { nbCells =
                [ codeCell 1 ST.Haskell "x = 1"
                , codeCell 2 ST.Haskell "y = x + 1"
                ]
            }
    rn <- setupReactive app
    let env = mkServerEnv app rn
    pure (app, env, mkApp app rn)

spec :: Spec
spec = describe "Web: NamedRoutes, ServerEnv, & EvNotebookSpine Stewards (AAA)" $ do
    it "keeps EvNotebookSpine under 4 KB even when a cell holds a 500 KB output" $ do
        let hugeOut = [OutputItem MimeHtml (T.replicate 500000 "x")]
            c1 = (codeCell 1 ST.Haskell "df"){cellOutputs = hugeOut}
            c2 = codeCell 2 ST.Haskell "y = 42"
            nb = Notebook "big.md" [c1, c2]

        let (title, spines) = notebookToSpine nb
            bytes = BS.length (LBS.toStrict (encode (EvNotebookSpine title spines)))

        bytes `shouldSatisfy` (< 4096)

    it "EvNotebookSpine payload size is invariant to untouched cell output size" $
        property $
            forAll (choose (1, 100000)) $ \(blobLen :: Int) ->
                let mkWith n =
                        let out = [OutputItem MimePlain (T.replicate n "a")]
                            c = (codeCell 1 ST.Haskell "x = 1"){cellOutputs = out}
                            (t, s) = notebookToSpine (Notebook "p.md" [c])
                         in LBS.length (encode (EvNotebookSpine t s))
                 in mkWith blobLen == mkWith 1

    it "POST /api/run-all accepts an empty body via LenientJSON" $ do
        (_, _, waiApp) <- mkWebFixture

        (status, _) <- callWai waiApp methodPost ["api", "run-all"] ""

        status `shouldBe` fromEnum status200

    it "POST /api/run-all atomically flushes dirty drafts in one request" $ do
        (app, _, waiApp) <- mkWebFixture
        let batch = DraftBatch [DraftEntry 1 "x = 99"]

        (status, _) <- callWai waiApp methodPost ["api", "run-all"] (encode batch)

        status `shouldBe` fromEnum status200
        nb <- readNotebook (appNotebook app)
        fmap cellSource (lookupCell 1 nb) `shouldBe` Just "x = 99"

    it "ServerEnv handles can be overridden purely without spawning a kernel" $ do
        (_, env, _) <- mkWebFixture
        let stubStatus = object ["stubbed" .= True]
            env' =
                env
                    { envKernel = (envKernel env){ksStatus = pure stubStatus}
                    }
            waiApp = mkAppFromEnv Nothing env'

        (status, body) <- callWai waiApp methodGet ["api", "kernel"] ""

        status `shouldBe` fromEnum status200
        decode body `shouldBe` Just stubStatus

    it
        "POST /api/viz/join returns collision-free renames and canonical Haskell source" $ do
        (_, _, waiApp) <- mkWebFixture
        let mkC n r = ColumnProfile n r (Just "nominal") (Just 10) 0 10 10 []
            req =
                JoinPlanRequest
                    "gdp"
                    "pop"
                    [mkC "country" "Text", mkC "value" "Double"]
                    [mkC "Country" "Text", mkC "value" "Double"]
                    []
                    InnerJoin
                    "joined"

        (status, body) <- callWai waiApp methodPost ["api", "viz", "join"] (encode req)

        status `shouldBe` fromEnum status200
        let Just res = decode body :: Maybe JoinPlanResult
        jpKeys res `shouldBe` [("country", "Country")]
        jpLeftRenames res `shouldBe` [("value", "value_gdp")]
        jpRightRenames res `shouldBe` [("value", "value_pop"), ("Country", "country")]
        T.isInfixOf "DT.innerJoin @'[\"country\"]" (jpSource res) `shouldBe` True
