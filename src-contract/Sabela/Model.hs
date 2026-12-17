{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

module Sabela.Model (
    module Sabela.Model.Cell,
    NotebookEvent (..),
    SessionStatus (..),
    statusTag,
    statusMessage,
    KernelPhase (..),
    kernelPhaseTag,
) where

import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.Text (Text)
import Sabela.Ids (EditId (..), ToolCallId (..), TurnId (..))
import Sabela.Model.Cell
import Sabela.Model.Status (
    KernelPhase (..),
    SessionStatus (..),
    kernelPhaseTag,
    statusMessage,
    statusTag,
 )

data NotebookEvent
    = EvCellUpdating Int
    | EvCellCompiling Int
    | EvCellPartialOutput Int Text
    | EvCellResult Int [OutputItem] (Maybe Text) [CellError] [CellError]
    | EvWidget Int Text Text
    | EvExecutionDone
    | EvSessionStatus SessionStatus
    | EvInstallLog Text
    | EvChatTextDelta TurnId Text
    | EvChatToolCall TurnId ToolCallId Text Value
    | EvChatToolResult TurnId ToolCallId Value
    | EvChatEditProposed (Maybe TurnId) EditId Int Text Text
    | EvChatDone TurnId
    | EvChatCancelled TurnId
    | EvChatError (Maybe TurnId) Text
    | EvNotebookChanged Notebook
    | EvNotebookSpine !Text ![CellSpine]
    | EvKernelSnapshot !Value
    | EvNotebookState Int [Int]
    | EvRunMode RunMode
    | EvKernelError KernelPhase Text [Int]
    | EvComponents Text Text Text
    | EvChatUsageUpdate TurnId Value
    | EvCellCache Int Text Text
    deriving (Show)

instance ToJSON NotebookEvent where
    toJSON (EvCellUpdating cid) =
        object ["type" .= ("cellUpdating" :: Text), "cellId" .= cid]
    toJSON (EvCellCompiling cid) =
        object ["type" .= ("cellCompiling" :: Text), "cellId" .= cid]
    toJSON (EvCellPartialOutput cid line) =
        object
            ["type" .= ("cellPartialOutput" :: Text), "cellId" .= cid, "line" .= line]
    toJSON (EvCellResult cid outputs err errs warns) =
        object
            [ "type" .= ("cellResult" :: Text)
            , "cellId" .= cid
            , "outputs" .= outputs
            , "error" .= err
            , "errors" .= errs
            , "warnings" .= warns
            ]
    toJSON (EvWidget cid name value) =
        object
            [ "type" .= ("widget" :: Text)
            , "cellId" .= cid
            , "name" .= name
            , "value" .= value
            ]
    toJSON EvExecutionDone =
        object ["type" .= ("executionDone" :: Text)]
    toJSON (EvSessionStatus msg) =
        object
            [ "type" .= ("sessionStatus" :: Text)
            , "state" .= statusTag msg
            , "message" .= statusMessage msg
            , "deps" .= case msg of
                SUpdateDeps deps -> deps
                _ -> []
            ]
    toJSON (EvComponents kind modName message) =
        object ["type" .= kind, "module" .= modName, "message" .= message]
    toJSON (EvKernelError phase message cellIds) =
        object
            [ "type" .= ("kernelError" :: Text)
            , "phase" .= kernelPhaseTag phase
            , "message" .= message
            , "cellIds" .= cellIds
            ]
    toJSON (EvInstallLog line) =
        object ["type" .= ("installLog" :: Text), "line" .= line]
    toJSON (EvChatTextDelta tid text) =
        object
            [ "type" .= ("chatTextDelta" :: Text)
            , "turnId" .= tid
            , "text" .= text
            ]
    toJSON (EvChatToolCall tid tcId toolName input) =
        object
            [ "type" .= ("chatToolCall" :: Text)
            , "turnId" .= tid
            , "toolCallId" .= tcId
            , "tool" .= toolName
            , "input" .= input
            ]
    toJSON (EvChatToolResult tid tcId result) =
        object
            [ "type" .= ("chatToolResult" :: Text)
            , "turnId" .= tid
            , "toolCallId" .= tcId
            , "result" .= result
            ]
    toJSON (EvChatEditProposed tid eid cid oldSrc newSrc) =
        object
            [ "type" .= ("chatEditProposed" :: Text)
            , "turnId" .= tid
            , "editId" .= eid
            , "cellId" .= cid
            , "oldSource" .= oldSrc
            , "newSource" .= newSrc
            ]
    toJSON (EvChatDone tid) =
        object ["type" .= ("chatDone" :: Text), "turnId" .= tid]
    toJSON (EvChatCancelled tid) =
        object ["type" .= ("chatCancelled" :: Text), "turnId" .= tid]
    toJSON (EvChatError tid msg) =
        object
            [ "type" .= ("chatError" :: Text)
            , "turnId" .= tid
            , "message" .= msg
            ]
    toJSON (EvNotebookChanged nb) =
        object ["type" .= ("notebookChanged" :: Text), "notebook" .= nb]
    toJSON (EvNotebookSpine title spines) =
        object
            [ "type" .= ("notebookSpine" :: Text)
            , "title" .= title
            , "cells" .= spines
            ]
    toJSON (EvKernelSnapshot status) =
        object ["type" .= ("kernelSnapshot" :: Text), "status" .= status]
    toJSON (EvNotebookState epoch staleIds) =
        object
            [ "type" .= ("notebookState" :: Text)
            , "epoch" .= epoch
            , "staleIds" .= staleIds
            ]
    toJSON (EvRunMode mode) =
        object ["type" .= ("runMode" :: Text), "mode" .= runModeTag mode]
    toJSON (EvChatUsageUpdate tid payload) =
        object
            [ "type" .= ("chatUsageUpdate" :: Text)
            , "turnId" .= tid
            , "usage" .= payload
            ]
    toJSON (EvCellCache cid status detail) =
        object
            [ "type" .= ("cellCache" :: Text)
            , "cellId" .= cid
            , "status" .= status
            , "detail" .= detail
            ]
