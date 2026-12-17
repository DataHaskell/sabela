{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeOperators #-}

{- | Record-based HTTP route definitions using Servant's 'NamedRoutes'.
Each domain lives in its own record so routes are matched by field name
rather than by position in a 74-element @:\<|\>@ chain.
-}
module Sabela.Web.Routes.Types (
    SabelaRoutes (..),
    NotebookRoutes (..),
    KernelRoutes (..),
    VizRoutes (..),
    FileRoutes (..),
    ComponentRoutes (..),
    HistoryRoutes (..),
    AiRoutes (..),
    RawRoutes (..),
) where

import Data.Aeson (Value)
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant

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
import Sabela.Model (Cell, Notebook)
import Sabela.Server.ImportPath (ImportPathRequest, ImportPathResult)
import qualified Sabela.SessionTypes as ST
import Sabela.Web.Env (LenientJSON)

data SabelaRoutes mode = SabelaRoutes
    { rtNotebook :: mode :- "api" :> NamedRoutes NotebookRoutes
    , rtKernel :: mode :- "api" :> NamedRoutes KernelRoutes
    , rtViz :: mode :- "api" :> NamedRoutes VizRoutes
    , rtFiles :: mode :- "api" :> NamedRoutes FileRoutes
    , rtComponents :: mode :- "api" :> "components" :> NamedRoutes ComponentRoutes
    , rtHistory :: mode :- "api" :> "history" :> NamedRoutes HistoryRoutes
    , rtAi :: mode :- "api" :> NamedRoutes AiRoutes
    , rtRaw :: mode :- NamedRoutes RawRoutes
    }
    deriving (Generic)

data NotebookRoutes mode = NotebookRoutes
    { nbGet :: mode :- "notebook" :> Get '[JSON] Notebook
    , nbLoad :: mode :- "load" :> ReqBody '[JSON] LoadRequest :> Post '[JSON] Notebook
    , nbSave :: mode :- "save" :> ReqBody '[JSON] SaveRequest :> Post '[JSON] Notebook
    , nbUpdateCell ::
        mode
            :- "cell"
                :> Capture "id" Int
                :> Header "X-Sabela-Session" Text
                :> ReqBody '[JSON] UpdateCell
                :> Put '[JSON] Cell
    , nbSaveSource ::
        mode
            :- "cell"
                :> Capture "id" Int
                :> "source"
                :> Header "X-Sabela-Session" Text
                :> ReqBody '[JSON] UpdateCell
                :> Put '[JSON] Cell
    , nbInsertCell ::
        mode :- "cell" :> ReqBody '[JSON] InsertCell :> Post '[JSON] Cell
    , nbDeleteCell :: mode :- "cell" :> Capture "id" Int :> Delete '[JSON] Notebook
    , nbSetLang ::
        mode
            :- "cell"
                :> Capture "id" Int
                :> "lang"
                :> ReqBody '[JSON] ST.CellLang
                :> Put '[JSON] Cell
    }
    deriving (Generic)

data KernelRoutes mode = KernelRoutes
    { krRunCell :: mode :- "run" :> Capture "id" Int :> Post '[JSON] RunResult
    , krRunAll ::
        mode
            :- "run-all"
                :> ReqBody '[LenientJSON] (Maybe DraftBatch)
                :> Post '[JSON] RunAllResult
    , krReset :: mode :- "reset" :> Post '[JSON] Notebook
    , krRestart :: mode :- "restart-kernel" :> Post '[JSON] NoContent
    , krRestartRunAll ::
        mode
            :- "restart-run-all"
                :> ReqBody '[LenientJSON] (Maybe DraftBatch)
                :> Post '[JSON] NoContent
    , krInterrupt :: mode :- "interrupt" :> Post '[JSON] NoContent
    , krStatus :: mode :- "kernel" :> Get '[JSON] Value
    , krGetMode :: mode :- "mode" :> Get '[JSON] RunModeUpdate
    , krSetMode ::
        mode :- "mode" :> ReqBody '[JSON] RunModeUpdate :> Put '[JSON] RunModeUpdate
    , krClearCell :: mode :- "clear" :> Capture "id" Int :> Post '[JSON] NoContent
    , krClearCache ::
        mode :- "cache" :> "clear" :> QueryParam "cell" Int :> Post '[JSON] Int
    , krComplete ::
        mode
            :- "complete" :> ReqBody '[JSON] CompleteRequest :> Post '[JSON] CompleteResult
    , krInfo ::
        mode :- "info" :> ReqBody '[JSON] InfoRequest :> Post '[JSON] InfoResult
    , krBindings :: mode :- "bindings" :> Get '[JSON] BindingsResult
    , krFrameQuery ::
        mode
            :- "frame"
                :> "query"
                :> ReqBody '[JSON] FrameQueryRequest
                :> Post '[JSON] FrameQueryResult
    , krExamples :: mode :- "examples" :> Get '[JSON] [Example]
    , krSetWidget ::
        mode :- "widget" :> ReqBody '[JSON] WidgetUpdate :> Post '[JSON] NoContent
    }
    deriving (Generic)

data VizRoutes mode = VizRoutes
    { vzSource ::
        mode
            :- "viz"
                :> "source"
                :> ReqBody '[JSON] VizSourceRequest
                :> Post '[JSON] VizSourceResult
    , vzJoin ::
        mode
            :- "viz"
                :> "join"
                :> ReqBody '[JSON] JoinPlanRequest
                :> Post '[JSON] JoinPlanResult
    , vzColumns ::
        mode
            :- "viz"
                :> "columns"
                :> QueryParam "binding" Text
                :> QueryParams "key" Text
                :> Get '[JSON] VizColumns
    , vzValues ::
        mode
            :- "viz"
                :> "values"
                :> QueryParam "binding" Text
                :> QueryParam "column" Text
                :> QueryParam "by" Text
                :> Get '[JSON] VizValues
    , vzImportPath ::
        mode
            :- "import-path"
                :> ReqBody '[JSON] ImportPathRequest
                :> Post '[JSON] ImportPathResult
    , vzDatasetPreview ::
        mode
            :- "dataset"
                :> "preview"
                :> QueryParam "path" Text
                :> QueryParam "rows" Int
                :> Get '[JSON] DatasetPreview
    }
    deriving (Generic)

data FileRoutes mode = FileRoutes
    { flList :: mode :- "files" :> QueryParam "path" Text :> Get '[JSON] [FileEntry]
    , flRead :: mode :- "file" :> QueryParam "path" Text :> Get '[JSON] Text
    , flPreview ::
        mode
            :- "file"
                :> "preview"
                :> QueryParam "path" Text
                :> QueryParam "offset" Int
                :> QueryParam "limit" Int
                :> Get '[JSON] FilePreview
    , flCreate ::
        mode
            :- "file"
                :> "create"
                :> ReqBody '[JSON] CreateFileRequest
                :> Post '[JSON] FileEntry
    , flWrite ::
        mode
            :- "file" :> "write" :> ReqBody '[JSON] WriteFileRequest :> Post '[JSON] Text
    , flDelete ::
        mode
            :- "file"
                :> "delete"
                :> ReqBody '[JSON] DeleteFileRequest
                :> Post '[JSON] NoContent
    , flRename ::
        mode
            :- "file"
                :> "rename"
                :> ReqBody '[JSON] RenameFileRequest
                :> Post '[JSON] NoContent
    }
    deriving (Generic)

data ComponentRoutes mode = ComponentRoutes
    { cmList :: mode :- Get '[JSON] [ComponentInfo]
    , cmExtract ::
        mode
            :- "extract" :> ReqBody '[JSON] ExtractRequest :> Post '[JSON] ExtractPreview
    , cmAccept ::
        mode :- "accept" :> ReqBody '[JSON] ExtractAccept :> Post '[JSON] Notebook
    , cmBundle ::
        mode :- "bundle" :> QueryParam "module" Text :> Get '[JSON] ComponentBundle
    , cmInstall ::
        mode
            :- "install" :> ReqBody '[JSON] InstallRequest :> Post '[JSON] ComponentInfo
    , cmStatus :: mode :- "status" :> Get '[JSON] ComponentStatus
    , cmDelete ::
        mode :- "delete" :> QueryParam "module" Text :> Post '[JSON] [ComponentInfo]
    }
    deriving (Generic)

data HistoryRoutes mode = HistoryRoutes
    { hiBegin :: mode :- "begin" :> ReqBody '[JSON] HistoryBegin :> Post '[JSON] ()
    , hiCommit :: mode :- "commit" :> Post '[JSON] (Maybe ActionInfo)
    , hiList :: mode :- Get '[JSON] [ActionInfo]
    , hiUndo ::
        mode :- "undo" :> ReqBody '[JSON] UndoRequest :> Post '[JSON] UndoResult
    }
    deriving (Generic)

data AiRoutes mode = AiRoutes
    { aiGetConfig :: mode :- "config" :> "ai" :> Get '[JSON] Value
    , aiSetConfig ::
        mode :- "config" :> "ai" :> ReqBody '[JSON] Value :> Post '[JSON] Value
    , aiChat ::
        mode :- "chat" :> ReqBody '[JSON] ChatRequest :> Post '[JSON] NoContent
    , aiCancel :: mode :- "chat" :> "cancel" :> Post '[JSON] NoContent
    , aiClear :: mode :- "chat" :> "clear" :> Post '[JSON] NoContent
    , aiAcceptEdit ::
        mode
            :- "chat"
                :> "edit"
                :> Capture "editId" Int
                :> "accept"
                :> Post '[JSON] (Maybe Cell)
    , aiRevertEdit ::
        mode
            :- "chat" :> "edit" :> Capture "editId" Int :> "revert" :> Post '[JSON] NoContent
    , aiHealth :: mode :- "ai" :> "health" :> Get '[JSON] Value
    , aiTools :: mode :- "ai" :> "tools" :> Get '[JSON] [ToolDef]
    , aiNotebook :: mode :- "ai" :> "notebook" :> Get '[JSON] Value
    , aiCallTool ::
        mode
            :- "ai"
                :> "tool"
                :> Header "X-Sabela-Session" Text
                :> ReqBody '[JSON] Value
                :> Post '[JSON] Value
    }
    deriving (Generic)

data RawRoutes mode = RawRoutes
    { rwEvents :: mode :- "api" :> "events" :> Raw
    , rwExportDashboard :: mode :- "api" :> "export" :> "dashboard" :> Raw
    , rwExportSlideshow :: mode :- "api" :> "export" :> "slideshow" :> Raw
    , rwExportNotebook :: mode :- "api" :> "export" :> "notebook" :> Raw
    , rwExportMarkdown :: mode :- "api" :> "export" :> "markdown" :> Raw
    , rwExportHaskell :: mode :- "api" :> "export" :> "haskell" :> Raw
    , rwExportLhs :: mode :- "api" :> "export" :> "lhs" :> Raw
    , rwExportReactive :: mode :- "api" :> "export" :> "reactive" :> Raw
    , rwDashboard :: mode :- "dashboard" :> Raw
    , rwSlideshow :: mode :- "slideshow" :> Raw
    , rwSandboxFrame :: mode :- "sandbox-frame" :> Raw
    , rwAsset :: mode :- "api" :> "asset" :> Raw
    , rwUpload :: mode :- "api" :> "upload" :> Raw
    , rwImportUrl :: mode :- "api" :> "import-url" :> Raw
    , rwVendor :: mode :- "vendor" :> Raw
    , rwStatic :: mode :- Raw
    }
    deriving (Generic)
