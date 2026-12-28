{-# LANGUAGE StrictData #-}

{- | Single atomic STM state machine for kernel runtime metadata.
Unifies build timing, loaded prelude, compiled modules, environment signature,
and context readiness so stale session state cannot survive a kernel replacement.
-}
module Sabela.State.KernelSlot (
    BuildPhase (..),
    LastKernelError (..),
    LiveKernelMeta (..),
    KernelRuntime (..),
    KernelAction (..),
    KernelState (..),
    KernelSlot,
    emptyKernelRuntime,
    stepKernelRuntime,
    newKernelSlot,
    readKernelRuntime,
    readKernelState,
    modifyKernelState,
    applyKernelAction,
    isKernelBuilding,
    kernelBuildingSince,
    liveCompiledModules,
    livePreludeLoaded,
    liveOptionalDisplays,
    liveContextReady,
    liveEnvOf,
) where

import Control.Concurrent.STM (
    TVar,
    atomically,
    modifyTVar',
    newTVarIO,
    readTVar,
    readTVarIO,
    writeTVar,
 )
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Data.Unique (Unique)
import Data.Word (Word64)
import Sabela.Deps (EnvSig)
import Sabela.Model (KernelPhase)
import qualified Sabela.SessionTypes as ST

data BuildPhase
    = NotBuilding
    | BuildingSince !Word64
    deriving (Eq, Show)

data LastKernelError = LastKernelError
    { lkePhase :: !KernelPhase
    , lkeMessage :: !Text
    , lkeCellIds :: ![Int]
    }
    deriving (Eq, Show)

data LiveKernelMeta = LiveKernelMeta
    { lkmSessionId :: !Unique
    , lkmEnvSig :: !(Maybe EnvSig)
    , lkmContextGen :: !(Maybe Int)
    , lkmPreludeLoaded :: !Bool
    , lkmOptionalDisplays :: !(S.Set Text)
    , lkmCompiledModules :: !(M.Map Text Text)
    }
    deriving (Eq)

data KernelRuntime = KernelRuntime
    { krBuild :: !BuildPhase
    , krLive :: !(Maybe LiveKernelMeta)
    , krLastError :: !(Maybe LastKernelError)
    }
    deriving (Eq)

data KernelAction
    = ActStartBuild !Word64
    | ActFinishBuild
    | ActRecordKernelError !LastKernelError
    | ActClearKernelError
    | ActInstallSession !Unique !(Maybe EnvSig)
    | ActClearSession
    | ActRecordEnv !Unique !EnvSig
    | ActMarkContextReady !Unique !Int
    | ActSetPreludeLoaded !Unique
    | ActMarkOptionalDisplays !Unique !(S.Set Text)
    | ActForgetPrelude
    | ActSetCompiledModules !Unique !(M.Map Text Text)
    | ActForgetCompiledModules

data KernelState = KernelState
    { ksRuntime :: !KernelRuntime
    , ksSession :: !(Maybe ST.SessionBackend)
    , ksEpoch :: !Int
    }

newtype KernelSlot = KernelSlot (TVar KernelState)

emptyKernelRuntime :: KernelRuntime
emptyKernelRuntime = KernelRuntime NotBuilding Nothing Nothing

-- | Pure transition over kernel metadata; guards live updates by session id.
stepKernelRuntime :: KernelAction -> KernelRuntime -> KernelRuntime
stepKernelRuntime act kr = case act of
    ActStartBuild t -> kr{krBuild = BuildingSince t, krLastError = Nothing}
    ActFinishBuild -> kr{krBuild = NotBuilding}
    ActRecordKernelError err -> kr{krLastError = Just err}
    ActClearKernelError -> kr{krLastError = Nothing}
    ActInstallSession uid mEnv ->
        kr
            { krLive = Just (LiveKernelMeta uid mEnv Nothing False S.empty M.empty)
            , krLastError = Nothing
            }
    ActClearSession -> kr{krLive = Nothing}
    ActRecordEnv uid sig ->
        updateFor uid (\m -> m{lkmEnvSig = Just sig}) kr
    ActMarkContextReady uid gen ->
        updateFor uid (\m -> m{lkmContextGen = Just gen}) kr
    ActSetPreludeLoaded uid ->
        updateFor uid (\m -> m{lkmPreludeLoaded = True}) kr
    ActMarkOptionalDisplays uid names ->
        updateFor uid (\m -> m{lkmOptionalDisplays = S.union (lkmOptionalDisplays m) names}) kr
    ActForgetPrelude ->
        kr{krLive = fmap (\m -> m{lkmPreludeLoaded = False, lkmOptionalDisplays = S.empty}) (krLive kr)}
    ActSetCompiledModules uid mods ->
        updateFor uid (\m -> m{lkmCompiledModules = mods}) kr
    ActForgetCompiledModules ->
        kr{krLive = fmap (\m -> m{lkmCompiledModules = M.empty}) (krLive kr)}

updateFor ::
    Unique -> (LiveKernelMeta -> LiveKernelMeta) -> KernelRuntime -> KernelRuntime
updateFor uid f kr = case krLive kr of
    Just m | lkmSessionId m == uid -> kr{krLive = Just (f m)}
    Nothing -> kr
    Just _ -> kr

newKernelSlot :: IO KernelSlot
newKernelSlot = KernelSlot <$> newTVarIO (KernelState emptyKernelRuntime Nothing 0)

readKernelRuntime :: KernelSlot -> IO KernelRuntime
readKernelRuntime (KernelSlot tv) = ksRuntime <$> readTVarIO tv

readKernelState :: KernelSlot -> IO KernelState
readKernelState (KernelSlot tv) = readTVarIO tv

modifyKernelState :: KernelSlot -> (KernelState -> (KernelState, a)) -> IO a
modifyKernelState (KernelSlot tv) f = atomically $ do
    st <- readTVar tv
    let (st', a) = f st
    st' `seq` writeTVar tv st'
    pure a

applyKernelAction :: KernelSlot -> KernelAction -> IO ()
applyKernelAction (KernelSlot tv) act =
    atomically $
        modifyTVar' tv (\st -> st{ksRuntime = stepKernelRuntime act (ksRuntime st)})

isKernelBuilding :: KernelRuntime -> Bool
isKernelBuilding kr = case krBuild kr of
    BuildingSince _ -> True
    NotBuilding -> False

kernelBuildingSince :: KernelRuntime -> Maybe Word64
kernelBuildingSince kr = case krBuild kr of
    BuildingSince t -> Just t
    NotBuilding -> Nothing

liveCompiledModules :: Unique -> KernelRuntime -> M.Map Text Text
liveCompiledModules uid kr = case krLive kr of
    Just m | lkmSessionId m == uid -> lkmCompiledModules m
    _ -> M.empty

livePreludeLoaded :: Unique -> KernelRuntime -> Bool
livePreludeLoaded uid kr = case krLive kr of
    Just m -> lkmSessionId m == uid && lkmPreludeLoaded m
    Nothing -> False

liveOptionalDisplays :: Unique -> KernelRuntime -> S.Set Text
liveOptionalDisplays uid kr = case krLive kr of
    Just m | lkmSessionId m == uid -> lkmOptionalDisplays m
    _ -> S.empty

liveContextReady :: Unique -> Int -> KernelRuntime -> Bool
liveContextReady uid gen kr = case krLive kr of
    Just m -> lkmSessionId m == uid && lkmContextGen m == Just gen
    Nothing -> False

liveEnvOf :: KernelRuntime -> Maybe (Unique, EnvSig)
liveEnvOf kr = do
    m <- krLive kr
    sig <- lkmEnvSig m
    pure (lkmSessionId m, sig)
