{-# LANGUAGE DataKinds, GADTs, KindSignatures #-}
module SharedChat
 ( AuthorKind(..), Chat, ChatConfig, ChatFrame(..), ChatId(..), ChatMessage(..), ChatRefusal(..), Draft(..)
 , Heartbeat(..), HistoryAccess(..), InvitationId(..), JoinRequest(..), JoinRequestId(..), JoinState(..), LastSeen(..)
 , Leadership(..), Length(..), Member, MemberName(..), MessageId(..), MessageText, Msec(..), PairingCode(..), PostStatus(..), Remover(..)
 , Retention(..), Role(..), Seat(..), Seats(..), Send(..), Sequence(..), Silence(..), SomeMember(..), StoredAt(..)
 , Timestamp(..)
 , acceptJoin, historyFor, hostAvailable, invite, makeConfig, messageText, newChat, nextLead, post, receive
 , heardFrom, removeMember, replyRecipients, requestJoin, undeliveredExpired
 , acceptHandler, chatFrame, chatViewHandler, createChatHandler, frameValue, inviteHandler, joinHandler
 , joinStateHandler, loadChat, loadJoin, messagesHandler, onChatFrame, postHandler, saveChat, saveJoin, sendAlive ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Aeson (Value)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Environment (EnvironmentId)
import Types (Service)
import Yoke (WriterClaim)

newtype Timestamp = Timestamp Natural deriving (Eq, Ord, Show)
newtype StoredAt = StoredAt Timestamp deriving (Eq, Ord, Show)
newtype Msec = Msec Natural deriving (Eq, Ord, Show)
newtype Retention = Retention Msec deriving (Eq, Ord, Show)
newtype Silence = Silence Msec deriving (Eq, Ord, Show)
newtype Heartbeat = Heartbeat Msec deriving (Eq, Ord, Show)
newtype Length = Length Natural deriving (Eq, Ord, Show)
newtype Seats = Seats Natural deriving (Eq, Ord, Show)
newtype Sequence = Sequence Natural deriving (Eq, Ord, Show)
newtype ChatId = ChatId Text deriving (Eq, Ord, Show)
newtype MessageId = MessageId Text deriving (Eq, Ord, Show)
newtype InvitationId = InvitationId Text deriving (Eq, Ord, Show)
newtype JoinRequestId = JoinRequestId Text deriving (Eq, Ord, Show)
newtype PairingCode = PairingCode Text deriving (Eq, Show)
newtype MemberName = MemberName Text deriving (Eq, Show)
newtype MessageText = MessageText Text deriving (Eq, Show)
newtype Remover = Remover EnvironmentId deriving (Eq, Show)

data HistoryAccess = HistoryShared | HistoryHidden deriving (Eq, Show)

data ChatConfig = ChatConfig
 { maxMembersIncludingOwner :: Seats, maxMessageLength :: Length, undeliveredRetention :: Retention
 , hostSilence :: Silence, heartbeat :: Heartbeat, newMembersSee :: HistoryAccess } deriving (Eq, Show)

data ChatRefusal
 = TooFewSeats | NoMessageLength | NoRetention | NoSilenceTime | NoHeartbeatTime | HeartbeatNotBelowSilence
 | NoFreeSeat | UnknownInvitation | InvitationUsed | NoSuchRequest | CodeMismatch
 | NotOwner | NotAMember | SapiNotOnLead | TooLong | StaleLead
 deriving (Eq, Show)

data Role = Owner | Guest deriving (Eq, Show)

newtype LastSeen = LastSeen Timestamp deriving (Eq, Ord, Show)

data Seat = Seat
 { seatHost :: EnvironmentId, seatName :: MemberName, seatRole :: Role, registeredAt :: Timestamp
 , seatLastSeen :: LastSeen, seatInvitation :: Maybe InvitationId } deriving (Eq, Show)

data JoinRequest = JoinRequest { requestId :: JoinRequestId, requestInvitation :: InvitationId, requestCode :: PairingCode }
 deriving (Eq, Show)

data JoinState = Waiting | Refused | Admitted deriving (Eq, Show)

data MemberState = Invited | Joined | Departed

data Member (state :: MemberState) where
 InvitedMember :: EnvironmentId -> MemberName -> JoinRequest -> Member 'Invited
 JoinedMember :: Seat -> Sequence -> Member 'Joined
 DepartedMember :: Seat -> Member 'Departed

data SomeMember where
 SomeMember :: Member state -> SomeMember

data Leadership = Led WriterClaim | Leaderless (Maybe WriterClaim) deriving (Eq, Show)

data AuthorKind = Human | Sapi deriving (Eq, Show)

data Draft = Draft { draftId :: MessageId, draftAuthor :: EnvironmentId, draftKind :: AuthorKind, draftText :: MessageText }
 deriving (Eq, Show)

data ChatMessage = ChatMessage { messageDraft :: Draft, messageSequence :: Sequence } deriving (Eq, Show)

data PostStatus = Pending | Confirmed Sequence deriving (Eq, Show)

data Chat = Chat
 { chatConfig :: ChatConfig, chatMembers :: M.Map EnvironmentId SomeMember, openInvitations :: S.Set InvitationId
 , leadership :: Leadership, history :: [ChatMessage] }

newtype Send = Send (EnvironmentId -> ChatFrame -> IO ())

data ChatFrame
 = JoinAsk ChatId MemberName JoinRequest
 | JoinAnswer ChatId JoinRequestId JoinState
 | Forward ChatId Draft
 | Settled ChatId WriterClaim [ChatMessage]
 | Alive ChatId
 deriving (Eq, Show)

makeConfig :: Seats -> Length -> Retention -> Silence -> Heartbeat -> HistoryAccess -> Either ChatRefusal ChatConfig

newChat :: ChatConfig -> Seat -> Chat

invite :: InvitationId -> Chat -> Either ChatRefusal Chat

requestJoin :: EnvironmentId -> MemberName -> JoinRequest -> Chat -> Either ChatRefusal Chat

acceptJoin :: EnvironmentId -> PairingCode -> Timestamp -> Chat -> Either ChatRefusal Chat

admit :: Timestamp -> Sequence -> Member 'Invited -> Member 'Joined

removeMember :: Remover -> EnvironmentId -> Chat -> Either ChatRefusal Chat

heardFrom :: EnvironmentId -> Timestamp -> Chat -> Chat

hostAvailable :: ChatConfig -> Timestamp -> Member 'Joined -> Bool

nextLead :: Timestamp -> Chat -> Leadership

messageText :: ChatConfig -> Text -> Either ChatRefusal MessageText

post :: EnvironmentId -> Draft -> Chat -> Either ChatRefusal (PostStatus, Chat)

receive :: WriterClaim -> [ChatMessage] -> Chat -> Either ChatRefusal Chat

historyFor :: EnvironmentId -> Chat -> [ChatMessage]

undeliveredExpired :: ChatConfig -> Timestamp -> StoredAt -> Bool

replyRecipients :: Chat -> [EnvironmentId]

chatFrame :: Value -> Maybe ChatFrame

frameValue :: ChatFrame -> Value

loadChat :: Service -> ChatId -> IO (Maybe Chat)

saveChat :: Service -> ChatId -> Chat -> IO ()

loadJoin :: Service -> JoinRequestId -> IO (Maybe JoinState)

saveJoin :: Service -> JoinRequestId -> JoinState -> IO ()

onChatFrame :: Service -> Send -> Timestamp -> EnvironmentId -> ChatFrame -> IO ()

sendAlive :: Service -> Send -> Timestamp -> IO ()

createChatHandler :: Service -> Value -> IO Value

chatViewHandler :: Service -> ChatId -> IO Value

inviteHandler :: Service -> ChatId -> IO Value

joinHandler :: Service -> Send -> Value -> IO Value

joinStateHandler :: Service -> JoinRequestId -> IO Value

acceptHandler :: Service -> Send -> ChatId -> Value -> IO Value

postHandler :: Service -> Send -> ChatId -> Value -> IO Value

messagesHandler :: Service -> ChatId -> IO Value
