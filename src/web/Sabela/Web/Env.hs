{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE StrictData #-}

{- | The Handle Pattern for Sabela's HTTP layer.
Groups capabilities into focused service records inside one 'ServerEnv',
eliminating inconsistent @(app)@ vs @(app, rn)@ vs @(rn, app)@ wiring.
-}
module Sabela.Web.Env (
    LenientJSON,
    ServerEnv (..),
    NotebookService (..),
    KernelService (..),
    VizService (..),
    FileService (..),
    ComponentService (..),
    HistoryService (..),
    AiService (..),
    RawService (..),
    mkServerEnv,
) where

import Data.Aeson (FromJSON, Value, eitherDecode)
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import Network.Wai (Application)
import Servant (
    Accept (..),
    Handler,
    JSON,
    MimeUnrender (..),
    NoContent,
    Proxy (..),
 )

import Sabela.Anthropic.Types (ToolDef)
import Sabela.Api
import Sabela.Api.Bindings (BindingsResult)
import Sabela.Api.Components (
    ComponentBundle,
    ComponentInfo,
    ComponentStatus,
    ExtractAccept,
    ExtractPreview,
    ExtractRequest,
    InstallRequest,
 )
import Sabela.Api.FrameQuery (FrameQueryRequest, FrameQueryResult)
import Sabela.Api.History (ActionInfo, HistoryBegin, UndoRequest, UndoResult)
import Sabela.Api.Viz (VizSourceRequest, VizSourceResult)
import Sabela.Api.Viz.Columns (VizColumns, VizValues)
import Sabela.Api.Viz.Join (JoinPlanRequest, JoinPlanResult)
import Sabela.Handlers (ReactiveNotebook)
import Sabela.Model (Cell, Notebook)
import Sabela.Server.Ai
import Sabela.Server.Bindings (bindingsH)
import Sabela.Server.Components
import Sabela.Server.Dataset (datasetPreviewH)
import Sabela.Server.Export
import Sabela.Server.Files
import Sabela.Server.FrameQuery (frameQueryH)
import Sabela.Server.History
import Sabela.Server.Import (importUrlApp)
import Sabela.Server.ImportPath (
    ImportPathRequest,
    ImportPathResult,
    importPathH,
 )
import Sabela.Server.Notebook
import Sabela.Server.Run
import Sabela.Server.Static
import Sabela.Server.Vendor (vendorApp)
import Sabela.Server.Viz (vizColumnsH, vizJoinH, vizSourceH, vizValuesH)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App)

-- | Accepts @application/json@ with either an empty body or a JSON payload.
data LenientJSON

instance Accept LenientJSON where
    contentTypes _ = contentTypes (Proxy :: Proxy JSON)

instance (FromJSON a) => MimeUnrender LenientJSON (Maybe a) where
    mimeUnrender _ bs
        | LBS.null bs = Right Nothing
        | otherwise = Just <$> eitherDecode bs

data NotebookService = NotebookService
    { nsGet :: Handler Notebook
    , nsLoad :: LoadRequest -> Handler Notebook
    , nsSave :: SaveRequest -> Handler Notebook
    , nsUpdateCell :: Int -> Maybe Text -> UpdateCell -> Handler Cell
    , nsSaveSource :: Int -> Maybe Text -> UpdateCell -> Handler Cell
    , nsInsertCell :: InsertCell -> Handler Cell
    , nsDeleteCell :: Int -> Handler Notebook
    , nsSetLang :: Int -> ST.CellLang -> Handler Cell
    }

data KernelService = KernelService
    { ksRunCell :: Int -> Handler RunResult
    , ksRunAll :: Maybe DraftBatch -> Handler RunAllResult
    , ksReset :: Handler Notebook
    , ksRestart :: Handler NoContent
    , ksRestartRunAll :: Maybe DraftBatch -> Handler NoContent
    , ksInterrupt :: Handler NoContent
    , ksStatus :: Handler Value
    , ksGetMode :: Handler RunModeUpdate
    , ksSetMode :: RunModeUpdate -> Handler RunModeUpdate
    , ksClearCell :: Int -> Handler NoContent
    , ksClearCache :: Maybe Int -> Handler Int
    , ksComplete :: CompleteRequest -> Handler CompleteResult
    , ksInfo :: InfoRequest -> Handler InfoResult
    , ksBindings :: Handler BindingsResult
    , ksFrameQuery :: FrameQueryRequest -> Handler FrameQueryResult
    , ksExamples :: Handler [Example]
    , ksSetWidget :: WidgetUpdate -> Handler NoContent
    }

data VizService = VizService
    { vsSource :: VizSourceRequest -> Handler VizSourceResult
    , vsJoin :: JoinPlanRequest -> Handler JoinPlanResult
    , vsColumns :: Maybe Text -> [Text] -> Handler VizColumns
    , vsValues :: Maybe Text -> Maybe Text -> Maybe Text -> Handler VizValues
    , vsImportPath :: ImportPathRequest -> Handler ImportPathResult
    , vsDatasetPreview :: Maybe Text -> Maybe Int -> Handler DatasetPreview
    }

data FileService = FileService
    { fsList :: Maybe Text -> Handler [FileEntry]
    , fsRead :: Maybe Text -> Handler Text
    , fsPreview :: Maybe Text -> Maybe Int -> Maybe Int -> Handler FilePreview
    , fsCreate :: CreateFileRequest -> Handler FileEntry
    , fsWrite :: WriteFileRequest -> Handler Text
    , fsDelete :: DeleteFileRequest -> Handler NoContent
    , fsRename :: RenameFileRequest -> Handler NoContent
    }

data ComponentService = ComponentService
    { csList :: Handler [ComponentInfo]
    , csExtract :: ExtractRequest -> Handler ExtractPreview
    , csAccept :: ExtractAccept -> Handler Notebook
    , csBundle :: Maybe Text -> Handler ComponentBundle
    , csInstall :: InstallRequest -> Handler ComponentInfo
    , csStatus :: Handler ComponentStatus
    , csDelete :: Maybe Text -> Handler [ComponentInfo]
    }

data HistoryService = HistoryService
    { hsBegin :: HistoryBegin -> Handler ()
    , hsCommit :: Handler (Maybe ActionInfo)
    , hsList :: Handler [ActionInfo]
    , hsUndo :: UndoRequest -> Handler UndoResult
    }

data AiService = AiService
    { aisGetConfig :: Handler Value
    , aisSetConfig :: Value -> Handler Value
    , aisChat :: ChatRequest -> Handler NoContent
    , aisCancel :: Handler NoContent
    , aisClear :: Handler NoContent
    , aisAcceptEdit :: Int -> Handler (Maybe Cell)
    , aisRevertEdit :: Int -> Handler NoContent
    , aisHealth :: Handler Value
    , aisTools :: Handler [ToolDef]
    , aisNotebook :: Handler Value
    , aisCallTool :: Maybe Text -> Value -> Handler Value
    }

data RawService = RawService
    { rsEvents :: Application
    , rsExportDashboard :: Application
    , rsExportSlideshow :: Application
    , rsExportNotebook :: Application
    , rsExportMarkdown :: Application
    , rsExportHaskell :: Application
    , rsExportLhs :: Application
    , rsExportReactive :: Application
    , rsDashboard :: Application
    , rsSlideshow :: Application
    , rsSandboxFrame :: Application
    , rsAsset :: Application
    , rsUpload :: Application
    , rsImportUrl :: Application
    , rsVendor :: Application
    , rsStatic :: Application
    }

data ServerEnv = ServerEnv
    { envNotebook :: NotebookService
    , envKernel :: KernelService
    , envViz :: VizService
    , envFiles :: FileService
    , envComponents :: ComponentService
    , envHistory :: HistoryService
    , envAi :: AiService
    , envRaw :: RawService
    }

mkServerEnv :: App -> ReactiveNotebook -> ServerEnv
mkServerEnv app rn =
    ServerEnv
        { envNotebook =
            NotebookService
                { nsGet = getNotebookH app
                , nsLoad = loadNotebookH app rn
                , nsSave = saveNotebookH app
                , nsUpdateCell = updateCellH app rn
                , nsSaveSource = saveCellSourceH app
                , nsInsertCell = insertCellH app
                , nsDeleteCell = deleteCellH app
                , nsSetLang = setCellLangH app
                }
        , envKernel =
            KernelService
                { ksRunCell = runCellH rn
                , ksRunAll = runAllBatchH app rn
                , ksReset = resetH rn app
                , ksRestart = restartKernelH rn
                , ksRestartRunAll = restartRunAllBatchH app rn
                , ksInterrupt = interruptKernelH app
                , ksStatus = kernelStatusH app
                , ksGetMode = getModeH app
                , ksSetMode = setModeH app rn
                , ksClearCell = clearCellH app
                , ksClearCache = clearCacheH app
                , ksComplete = completeH app
                , ksInfo = infoH app
                , ksBindings = bindingsH app
                , ksFrameQuery = frameQueryH app
                , ksExamples = examplesH
                , ksSetWidget = setWidgetH app rn
                }
        , envViz =
            VizService
                { vsSource = vizSourceH app
                , vsJoin = vizJoinH
                , vsColumns = vizColumnsH app
                , vsValues = vizValuesH app
                , vsImportPath = importPathH app
                , vsDatasetPreview = datasetPreviewH app
                }
        , envFiles =
            FileService
                { fsList = listFilesH app
                , fsRead = readFileH app
                , fsPreview = readFilePreviewH app
                , fsCreate = createFileH app
                , fsWrite = writeFileH app
                , fsDelete = deleteFileH app
                , fsRename = renameFileH app
                }
        , envComponents =
            ComponentService
                { csList = listComponentsH app
                , csExtract = extractPreviewH app
                , csAccept = extractAcceptH app
                , csBundle = componentBundleH app
                , csInstall = installComponentH app
                , csStatus = componentStatusH app
                , csDelete = deleteComponentH app
                }
        , envHistory =
            HistoryService
                { hsBegin = historyBeginH app
                , hsCommit = historyCommitH app
                , hsList = historyListH app
                , hsUndo = historyUndoH app rn
                }
        , envAi =
            AiService
                { aisGetConfig = getAIConfigH app
                , aisSetConfig = setAIConfigH app
                , aisChat = chatMessageH app rn
                , aisCancel = chatCancelH app
                , aisClear = chatClearH app
                , aisAcceptEdit = chatAcceptEditH app rn
                , aisRevertEdit = chatRevertEditH app
                , aisHealth = aiHealthH app
                , aisTools = aiToolsH
                , aisNotebook = aiNotebookH app
                , aisCallTool = aiToolH app rn
                }
        , envRaw =
            RawService
                { rsEvents = sseApp app
                , rsExportDashboard = exportDashboardApp app
                , rsExportSlideshow = exportSlideshowApp app
                , rsExportNotebook = exportNotebookApp app
                , rsExportMarkdown = exportMarkdownApp app
                , rsExportHaskell = exportHaskellApp app
                , rsExportLhs = exportLhsApp app
                , rsExportReactive = exportReactiveApp app
                , rsDashboard = dashboardApp
                , rsSlideshow = slideshowApp
                , rsSandboxFrame = sandboxFrameApp
                , rsAsset = assetApp app
                , rsUpload = uploadApp app
                , rsImportUrl = importUrlApp app
                , rsVendor = vendorApp
                , rsStatic = staticApp
                }
        }
