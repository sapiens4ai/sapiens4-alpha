module Sapiens.SharedChatVisitor
  ( ChatId(..), Draft, DraftId(..), DraftRefusal(..), DraftState(..), DraftText, HostId(..), HostLink(..), PendingLimit
  , VisitorConfig, VisitorFrame(..), VisitorId(..), VisitorOperation(..), VisitorState, WritingOrder(..)
  , draftText, draftsOf, hostOnline, linkChanged, markSent, readyToSend, refuseChat, settle, startDraft, visibleChats
  , visitorConfig
  , decodeFrame, draftStore, loadState, onHostLink, onVisitorFrame, perform, readOperation, saveState, sendDrafts
  ) where

import Prelude
import Data.Argonaut.Core (Json)
import Data.Either (Either)
import Data.Map (Map)
import Data.Maybe (Maybe)
import Data.Set (Set)
import Data.Tuple (Tuple)
import Effect.Aff (Aff)
import Sapiens.BrowserDatabase as Database

newtype ChatId = ChatId String
derive instance eqChatId :: Eq ChatId
derive instance ordChatId :: Ord ChatId

newtype DraftId = DraftId String
derive instance eqDraftId :: Eq DraftId
derive instance ordDraftId :: Ord DraftId

newtype HostId = HostId String
derive instance eqHostId :: Eq HostId
derive instance ordHostId :: Ord HostId

newtype VisitorId = VisitorId String
derive instance eqVisitorId :: Eq VisitorId

newtype WritingOrder = WritingOrder Int
derive instance eqWritingOrder :: Eq WritingOrder
derive instance ordWritingOrder :: Ord WritingOrder

newtype PendingLimit = PendingLimit Int

newtype DraftText = DraftText String

newtype VisitorConfig = VisitorConfig { maxPendingDrafts :: PendingLimit }

data DraftState = Waiting | Sent | Refused
derive instance eqDraftState :: Eq DraftState

data HostLink = Connected | Disconnected
derive instance eqHostLink :: Eq HostLink

data DraftRefusal = PhoneFull | NotAMember

newtype Draft = Draft { id :: DraftId, chat :: ChatId, writingOrder :: WritingOrder, state :: DraftState, text :: DraftText }

newtype VisitorState = VisitorState
  { visitor :: VisitorId, config :: VisitorConfig, memberChats :: Set ChatId
  , hostLinks :: Map ChatId (Map HostId HostLink), drafts :: Array Draft }

data VisitorOperation = VisitorJoin | VisitorPost | VisitorDrafts | VisitorChats | VisitorConfigure

data VisitorFrame = Joined ChatId | JoinRefused ChatId | Settled ChatId (Array DraftId) | Removed ChatId

visitorConfig :: Int -> Maybe VisitorConfig

draftText :: String -> Maybe DraftText

startDraft :: DraftId -> ChatId -> DraftText -> VisitorState -> Either DraftRefusal (Tuple Draft VisitorState)

hostOnline :: ChatId -> VisitorState -> Boolean

readyToSend :: ChatId -> VisitorState -> Array Draft

markSent :: Array DraftId -> VisitorState -> VisitorState

settle :: Array DraftId -> VisitorState -> VisitorState

refuseChat :: ChatId -> VisitorState -> VisitorState

linkChanged :: ChatId -> HostId -> HostLink -> VisitorState -> VisitorState

visibleChats :: VisitorState -> Array ChatId

draftsOf :: ChatId -> VisitorState -> Array Draft

readOperation :: String -> Maybe VisitorOperation

decodeFrame :: Json -> Maybe VisitorFrame

draftStore :: Database.Location

loadState :: Aff VisitorState

saveState :: VisitorState -> Aff Unit

sendDrafts :: ChatId -> Array Draft -> Aff Unit

onHostLink :: ChatId -> HostId -> HostLink -> Aff Unit

onVisitorFrame :: VisitorFrame -> Aff Unit

perform :: VisitorOperation -> Json -> Aff Json
