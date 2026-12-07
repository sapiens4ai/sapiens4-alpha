{-# LANGUAGE DataKinds, GADTs, KindSignatures #-}
module SharedChat
 ( AuthorKind(..), Chat, ChatConfig, ChatFrame(..), ChatId(..), ChatMessage(..), ChatRefusal(..), Draft(..)
 , HistoryAccess(..), InvitationId(..), JoinRequest(..), JoinRequestId(..), JoinState(..), Leadership(..), Length(..)
 , JoinedHost, Link(..), Member, MemberId(..), MemberName(..), MessageId(..), MessageText, Msec(..), PairingCode(..)
 , PostStatus(..), Remover(..), Retention(..), Role(..), Seat(..), Seats(..), Self(..), Send(..), Sequence(..), Silence(..)
 , SomeMember(..), StoredAt(..), Timestamp(..), VisitorId(..)
 , acceptJoin, historyFor, hostAvailable, invite, joinedHost, makeConfig, messageText, newChat, nextLead, post, receive
 , linkChanged, removeMember, replyRecipients, requestJoin, undeliveredExpired
 , acceptHandler, chatFrame, chatViewHandler, createChatHandler, frameValue, inviteHandler, joinHandler
 , joinStateHandler, loadChat, loadJoin, messagesHandler, onChatFrame, onLink, postHandler, removeHandler, saveChat
 , saveJoin ) where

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
newtype VisitorId = VisitorId Text deriving (Eq, Ord, Show)

data MemberId = HostMember EnvironmentId | VisitorMember VisitorId deriving (Eq, Ord, Show)

newtype Remover = Remover MemberId deriving (Eq, Show)

newtype Self = Self EnvironmentId deriving (Eq, Show)

data HistoryAccess = HistoryShared | HistoryHidden deriving (Eq, Show)

data ChatConfig = ChatConfig
 { maxMembersIncludingOwner :: Seats, maxMessageLength :: Length, undeliveredRetention :: Retention
 , hostSilence :: Silence, newMembersSee :: HistoryAccess } deriving (Eq, Show)

data ChatRefusal
 = TooFewSeats | NoMessageLength | NoRetention | NoSilenceTime
 | NoFreeSeat | UnknownInvitation | InvitationUsed | NoSuchRequest | CodeMismatch
 | NotOwner | NotAMember | SapiNotOnLead | TooLong | StaleLead
 deriving (Eq, Show)

data Role = Owner | Guest deriving (Eq, Show)

data Link = Connected | DisconnectedSince Timestamp deriving (Eq, Show)

data Seat = Seat
 { seatMember :: MemberId, seatName :: MemberName, seatRole :: Role, registeredAt :: Timestamp
 , seatLink :: Link, seatInvitation :: Maybe InvitationId } deriving (Eq, Show)

data JoinRequest = JoinRequest { requestId :: JoinRequestId, requestInvitation :: InvitationId, requestCode :: PairingCode }
 deriving (Eq, Show)

data JoinState = Waiting | Refused | Admitted deriving (Eq, Show)

data MemberState = Invited | Joined | Departed

data Member (state :: MemberState) where
 InvitedMember :: MemberId -> MemberName -> JoinRequest -> Member 'Invited
 JoinedMember :: Seat -> Sequence -> Member 'Joined
 DepartedMember :: Seat -> Member 'Departed

data SomeMember where
 SomeMember :: Member state -> SomeMember

newtype JoinedHost = JoinedHost (EnvironmentId, Member 'Joined)

data Leadership = Led WriterClaim | Leaderless (Maybe WriterClaim) deriving (Eq, Show)

data AuthorKind = Human | Sapi deriving (Eq, Show)

data Draft = Draft { draftId :: MessageId, draftAuthor :: MemberId, draftKind :: AuthorKind, draftText :: MessageText }
 deriving (Eq, Show)

data ChatMessage = ChatMessage { messageDraft :: Draft, messageSequence :: Sequence } deriving (Eq, Show)

data PostStatus = Pending | Confirmed Sequence deriving (Eq, Show)

data Chat = Chat
 { chatConfig :: ChatConfig, chatMembers :: M.Map MemberId SomeMember, openInvitations :: S.Set InvitationId
 , leadership :: Leadership, history :: [ChatMessage] }

newtype Send = Send (MemberId -> ChatFrame -> IO ())

data ChatFrame
 = JoinAsk ChatId MemberName JoinRequest
 | JoinAnswer ChatId JoinRequestId JoinState
 | Forward ChatId Draft
 | Settled ChatId WriterClaim [ChatMessage]
 | Removed ChatId
 deriving (Eq, Show)

makeConfig :: Seats -> Length -> Retention -> Silence -> HistoryAccess -> Either ChatRefusal ChatConfig

newChat :: ChatConfig -> Seat -> Chat

invite :: InvitationId -> Chat -> Either ChatRefusal Chat

requestJoin :: MemberId -> MemberName -> JoinRequest -> Chat -> Either ChatRefusal Chat

acceptJoin :: MemberId -> PairingCode -> Timestamp -> Chat -> Either ChatRefusal Chat

admit :: Timestamp -> Sequence -> Member 'Invited -> Member 'Joined

removeMember :: Remover -> MemberId -> Chat -> Either ChatRefusal Chat

linkChanged :: MemberId -> Link -> Chat -> Chat

joinedHost :: Member 'Joined -> Maybe JoinedHost

hostAvailable :: ChatConfig -> Timestamp -> JoinedHost -> Bool

nextLead :: Timestamp -> Chat -> Leadership

messageText :: ChatConfig -> Text -> Either ChatRefusal MessageText

post :: Self -> Draft -> Chat -> Either ChatRefusal (PostStatus, Chat)

receive :: WriterClaim -> [ChatMessage] -> Chat -> Either ChatRefusal Chat

historyFor :: MemberId -> Chat -> [ChatMessage]

undeliveredExpired :: ChatConfig -> Timestamp -> StoredAt -> Bool

replyRecipients :: Chat -> [MemberId]

chatFrame :: Value -> Maybe ChatFrame

frameValue :: ChatFrame -> Value

loadChat :: Service -> ChatId -> IO (Maybe Chat)

saveChat :: Service -> ChatId -> Chat -> IO ()

loadJoin :: Service -> JoinRequestId -> IO (Maybe JoinState)

saveJoin :: Service -> JoinRequestId -> JoinState -> IO ()

onChatFrame :: Service -> Send -> Timestamp -> MemberId -> ChatFrame -> IO ()

onLink :: Service -> Send -> MemberId -> Link -> IO ()

createChatHandler :: Service -> Value -> IO Value

chatViewHandler :: Service -> ChatId -> IO Value

inviteHandler :: Service -> ChatId -> IO Value

joinHandler :: Service -> Send -> Value -> IO Value

joinStateHandler :: Service -> JoinRequestId -> IO Value

acceptHandler :: Service -> Send -> ChatId -> Value -> IO Value

postHandler :: Service -> Send -> ChatId -> Value -> IO Value

removeHandler :: Service -> Send -> ChatId -> Value -> IO Value

messagesHandler :: Service -> ChatId -> IO Value
