{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Arrange-Act-Assert & QuickCheck state-machine stewards for 'KernelState'
and 'KernelSlot'. Guards against Cold-while-Building regressions and stale
session metadata leaking across kernel replacements.
-}
module Test.Runtime.KernelSlotSpec (spec) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Unique (newUnique)
import Sabela.AI.KernelState (
    KernelState (..),
    isOccupied,
    kernelStateJSON,
    kernelStateOf,
 )
import Sabela.Model (KernelPhase (..))
import Sabela.State.KernelSlot (
    KernelAction (..),
    KernelRuntime (..),
    LastKernelError (..),
    emptyKernelRuntime,
    isKernelBuilding,
    kernelBuildingSince,
    liveCompiledModules,
    liveContextReady,
    livePreludeLoaded,
    stepKernelRuntime,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.QuickCheck (Arbitrary (..), elements, ioProperty, property)

data StepOp
    = OpStartBuild
    | OpFinishBuild
    | OpInstallA
    | OpInstallB
    | OpClear
    | OpPreludeA
    | OpPreludeB
    | OpCompiledA
    | OpForgetPrelude
    | OpForgetCompiled
    deriving (Eq, Show)

instance Arbitrary StepOp where
    arbitrary =
        elements
            [ OpStartBuild
            , OpFinishBuild
            , OpInstallA
            , OpInstallB
            , OpClear
            , OpPreludeA
            , OpPreludeB
            , OpCompiledA
            , OpForgetPrelude
            , OpForgetCompiled
            ]

spec :: Spec
spec = describe "Runtime: KernelState & KernelSlot (AAA + QuickCheck)" $ do
    it "reports Building (not Cold) during an initial cold build" $ do
        let alive = False
            building = True

        let state = kernelStateOf alive 0 False building

        state `shouldBe` Building 0
        isOccupied state `shouldBe` True
        case kernelStateJSON state of
            Object o -> KM.lookup "state" o `shouldBe` Just (String "building")
            other -> error ("unexpected json: " ++ show other)

    it
        "installing a new session atomically wipes prior prelude and compiled modules"
        $ do
            uidA <- newUnique
            uidB <- newUnique
            let afterA =
                    foldl
                        (flip stepKernelRuntime)
                        emptyKernelRuntime
                        [ ActInstallSession uidA Nothing
                        , ActSetPreludeLoaded uidA
                        , ActSetCompiledModules uidA (M.singleton "Mod" "code")
                        , ActMarkContextReady uidA 42
                        ]

            let afterB = stepKernelRuntime (ActInstallSession uidB Nothing) afterA

            livePreludeLoaded uidA afterB `shouldBe` False
            livePreludeLoaded uidB afterB `shouldBe` False
            liveCompiledModules uidA afterB `shouldBe` M.empty
            liveContextReady uidA 42 afterB `shouldBe` False

    it "ignores stale session updates after a newer kernel is installed" $ do
        uidA <- newUnique
        uidB <- newUnique
        let afterB = stepKernelRuntime (ActInstallSession uidB Nothing) emptyKernelRuntime

        let afterStale = stepKernelRuntime (ActSetPreludeLoaded uidA) afterB

        livePreludeLoaded uidA afterStale `shouldBe` False
        livePreludeLoaded uidB afterStale `shouldBe` False

    it "does not resurrect a cleared session on late metadata updates" $ do
        uid <- newUnique
        let cleared =
                stepKernelRuntime
                    ActClearSession
                    (stepKernelRuntime (ActInstallSession uid Nothing) emptyKernelRuntime)

        let afterLate =
                foldl
                    (flip stepKernelRuntime)
                    cleared
                    [ ActSetPreludeLoaded uid
                    , ActSetCompiledModules uid (M.singleton "Mod" "code")
                    , ActMarkContextReady uid 7
                    ]

        isNothing (krLive afterLate) `shouldBe` True
        livePreludeLoaded uid afterLate `shouldBe` False
        liveCompiledModules uid afterLate `shouldBe` M.empty
        liveContextReady uid 7 afterLate `shouldBe` False

    it "maintains BuildPhase consistency across arbitrary action sequences" $
        property $ \(ops :: [StepOp]) -> ioProperty $ do
            uidA <- newUnique
            uidB <- newUnique
            let toAction op = case op of
                    OpStartBuild -> ActStartBuild 12345
                    OpFinishBuild -> ActFinishBuild
                    OpInstallA -> ActInstallSession uidA Nothing
                    OpInstallB -> ActInstallSession uidB Nothing
                    OpClear -> ActClearSession
                    OpPreludeA -> ActSetPreludeLoaded uidA
                    OpPreludeB -> ActSetPreludeLoaded uidB
                    OpCompiledA -> ActSetCompiledModules uidA (M.singleton "M" "x")
                    OpForgetPrelude -> ActForgetPrelude
                    OpForgetCompiled -> ActForgetCompiledModules

            let final = foldl (flip (stepKernelRuntime . toAction)) emptyKernelRuntime ops

            pure
                ( isKernelBuilding final == isJust (kernelBuildingSince final)
                    && not (livePreludeLoaded uidA final && livePreludeLoaded uidB final)
                )

    it "retains LastKernelError after build finishes and clears it on next build or install" $ do
        uid <- newUnique
        let err = LastKernelError KpBuildFailed "cabal build failed" [2]
            afterFail =
                foldl
                    (flip stepKernelRuntime)
                    emptyKernelRuntime
                    [ ActStartBuild 100
                    , ActRecordKernelError err
                    , ActFinishBuild
                    , ActClearSession
                    ]
            afterRetry = stepKernelRuntime (ActStartBuild 200) afterFail
            afterInstall = stepKernelRuntime (ActInstallSession uid Nothing) afterFail
        krLastError afterFail `shouldBe` Just err
        krLastError afterRetry `shouldBe` Nothing
        krLastError afterInstall `shouldBe` Nothing
