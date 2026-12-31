{- | Connects 'ServerEnv' service handles to 'SabelaRoutes' by record field name.
Every route takes its handler from the corresponding 'ServerEnv' handle.
-}
module Sabela.Web.Routes (
    sabelaRoutes,
    serveSabela,
) where

import Network.Wai (Application)
import Servant (Tagged (..))
import Servant.Server.Generic (AsServer, genericServe)

import Sabela.Web.Env
import Sabela.Web.Routes.Types

serveSabela :: ServerEnv -> Application
serveSabela = genericServe . sabelaRoutes
{-# NOINLINE serveSabela #-}

sabelaRoutes :: ServerEnv -> SabelaRoutes AsServer
sabelaRoutes env =
    SabelaRoutes
        { rtNotebook = notebookServer (envNotebook env)
        , rtKernel = kernelServer (envKernel env)
        , rtViz = vizServer (envViz env)
        , rtFiles = fileServer (envFiles env)
        , rtComponents = componentServer (envComponents env)
        , rtHistory = historyServer (envHistory env)
        , rtAi = aiServer (envAi env)
        , rtRaw = rawServer (envRaw env)
        }
{-# NOINLINE sabelaRoutes #-}

notebookServer :: NotebookService -> NotebookRoutes AsServer
notebookServer s =
    NotebookRoutes
        { nbGet = nsGet s
        , nbLoad = nsLoad s
        , nbSave = nsSave s
        , nbUpdateCell = nsUpdateCell s
        , nbSaveSource = nsSaveSource s
        , nbInsertCell = nsInsertCell s
        , nbDeleteCell = nsDeleteCell s
        , nbSetLang = nsSetLang s
        }

kernelServer :: KernelService -> KernelRoutes AsServer
kernelServer s =
    KernelRoutes
        { krRunCell = ksRunCell s
        , krRunAll = ksRunAll s
        , krReset = ksReset s
        , krRestart = ksRestart s
        , krRestartRunAll = ksRestartRunAll s
        , krInterrupt = ksInterrupt s
        , krStatus = ksStatus s
        , krGetMode = ksGetMode s
        , krSetMode = ksSetMode s
        , krClearCell = ksClearCell s
        , krClearCache = ksClearCache s
        , krComplete = ksComplete s
        , krInfo = ksInfo s
        , krBindings = ksBindings s
        , krFrameQuery = ksFrameQuery s
        , krExamples = ksExamples s
        , krSetWidget = ksSetWidget s
        }

vizServer :: VizService -> VizRoutes AsServer
vizServer s =
    VizRoutes
        { vzSource = vsSource s
        , vzJoin = vsJoin s
        , vzColumns = vsColumns s
        , vzValues = vsValues s
        , vzImportPath = vsImportPath s
        , vzDatasetPreview = vsDatasetPreview s
        }

fileServer :: FileService -> FileRoutes AsServer
fileServer s =
    FileRoutes
        { flList = fsList s
        , flRead = fsRead s
        , flPreview = fsPreview s
        , flCreate = fsCreate s
        , flWrite = fsWrite s
        , flDelete = fsDelete s
        , flRename = fsRename s
        }

componentServer :: ComponentService -> ComponentRoutes AsServer
componentServer s =
    ComponentRoutes
        { cmList = csList s
        , cmExtract = csExtract s
        , cmAccept = csAccept s
        , cmBundle = csBundle s
        , cmInstall = csInstall s
        , cmStatus = csStatus s
        , cmDelete = csDelete s
        }

historyServer :: HistoryService -> HistoryRoutes AsServer
historyServer s =
    HistoryRoutes
        { hiBegin = hsBegin s
        , hiCommit = hsCommit s
        , hiList = hsList s
        , hiUndo = hsUndo s
        }

aiServer :: AiService -> AiRoutes AsServer
aiServer s =
    AiRoutes
        { aiGetConfig = aisGetConfig s
        , aiSetConfig = aisSetConfig s
        , aiChat = aisChat s
        , aiCancel = aisCancel s
        , aiClear = aisClear s
        , aiAcceptEdit = aisAcceptEdit s
        , aiRevertEdit = aisRevertEdit s
        , aiHealth = aisHealth s
        , aiTools = aisTools s
        , aiNotebook = aisNotebook s
        , aiCallTool = aisCallTool s
        }

rawServer :: RawService -> RawRoutes AsServer
rawServer s =
    RawRoutes
        { rwEvents = Tagged (rsEvents s)
        , rwExportDashboard = Tagged (rsExportDashboard s)
        , rwExportSlideshow = Tagged (rsExportSlideshow s)
        , rwExportNotebook = Tagged (rsExportNotebook s)
        , rwExportMarkdown = Tagged (rsExportMarkdown s)
        , rwExportHaskell = Tagged (rsExportHaskell s)
        , rwExportLhs = Tagged (rsExportLhs s)
        , rwExportReactive = Tagged (rsExportReactive s)
        , rwDashboard = Tagged (rsDashboard s)
        , rwSlideshow = Tagged (rsSlideshow s)
        , rwSandboxFrame = Tagged (rsSandboxFrame s)
        , rwAsset = Tagged (rsAsset s)
        , rwUpload = Tagged (rsUpload s)
        , rwImportUrl = Tagged (rsImportUrl s)
        , rwVendor = Tagged (rsVendor s)
        , rwStatic = Tagged (rsStatic s)
        }
