import Std

namespace SharedChatVisitor

/-
<?why>let a phone only visitor take part in shared chats without running a host
<?what>the visitor reads and writes in chats it joined and its messages wait as drafts until a host confirms them
<?how>drafts stay on the phone while no host is online and go out in writing order once a host appears
-/

abbrev ChatId := String

abbrev HostId := String

abbrev DraftId := String

abbrev Length := Nat

abbrev WritingOrder := Nat

structure VisitorConfig where
  maxPendingDrafts : {value : Length // 0 < value}

inductive DraftState where
  | waiting
  | sent
  | refused
  deriving DecidableEq

structure Draft where
  draftId : DraftId
  chatId : ChatId
  writingOrder : WritingOrder
  draftState : DraftState

structure Visitor where
  visitorId : HostId
  memberChatIds : List ChatId

inductive HostLink where
  | connected
  | disconnected
  deriving DecidableEq

structure HostLinkState where
  hostId : HostId
  hostLink : HostLink

structure ChatPresence where
  chatId : ChatId
  hostLinks : List HostLinkState

/-<proposition>a host is online for the visitor while its link is connected-/
def SomeHostOnline (presence : ChatPresence) : Prop :=
  ∃ linkState ∈ presence.hostLinks, linkState.hostLink = .connected

/-<proposition>a visitor sees only chats it joined-/
def VisitorReadsOnlyMemberChats (visitor : Visitor) (shownChatId : ChatId) : Prop :=
  shownChatId ∈ visitor.memberChatIds

/-<proposition>a visitor never writes host storage-/
def VisitorNeverWritesStorage (storageWrittenByVisitor : Bool) : Prop :=
  storageWrittenByVisitor = false

/-<proposition>a new visitor message starts as a waiting draft-/
def VisitorPostStartsAsDraft (draftsBefore draftsAfter : List Draft) (newDraft : Draft) : Prop :=
  let draftIdsBefore : List DraftId := draftsBefore.map (fun draft => draft.draftId)
  let draftIsNew : Prop := newDraft.draftId ∉ draftIdsBefore ∧ newDraft ∈ draftsAfter
  let startsWaiting : Prop := newDraft.draftState = .waiting
  draftIsNew → startsWaiting

/-<proposition>no waiting draft is lost while no host is online-/
def DraftsKeptWhileNoHostOnline (presence : ChatPresence) (draftsBefore draftsAfter : List Draft) : Prop :=
  let noHostOnline : Prop := ¬ SomeHostOnline presence
  let waitingBefore : List Draft := draftsBefore.filter (fun draft => draft.chatId == presence.chatId && draft.draftState == .waiting)
  let everyDraftKept : Prop := ∀ draft ∈ waitingBefore, draft ∈ draftsAfter
  noHostOnline → everyDraftKept

/-<proposition>waiting drafts go out as soon as a host of the chat is online-/
def DraftsSentWhenHostOnline (presence : ChatPresence) (waitingDrafts : List Draft) (sentDraftIds : List DraftId) (waitedForTimer : Bool) : Prop :=
  let hostOnline : Prop := SomeHostOnline presence
  let chatDrafts : List Draft := waitingDrafts.filter (fun draft => draft.chatId == presence.chatId)
  let everyDraftSent : Prop := ∀ draft ∈ chatDrafts, draft.draftId ∈ sentDraftIds
  let sentAtOnce : Prop := waitedForTimer = false
  let sendsNow : Prop := everyDraftSent ∧ sentAtOnce
  hostOnline → sendsNow

/-<proposition>drafts of one chat go out in the order they were written-/
def DraftsKeepWritingOrder (chatId : ChatId) (sentDrafts : List Draft) : Prop :=
  let chatDrafts : List Draft := sentDrafts.filter (fun draft => draft.chatId == chatId)
  let sentOrders : List WritingOrder := chatDrafts.map (fun draft => draft.writingOrder)
  sentOrders.Pairwise (fun earlier later => earlier < later)

/-<proposition>a draft is confirmed at most once and then leaves the drafts-/
def DraftSentOnce (confirmedDraftIds : List DraftId) (draftsAfter : List Draft) : Prop :=
  let confirmedOnce : Prop := confirmedDraftIds.Nodup
  let confirmedLeaveDrafts : Prop := ∀ draft ∈ draftsAfter, draft.draftId ∉ confirmedDraftIds
  confirmedOnce ∧ confirmedLeaveDrafts

/-<proposition>pending drafts stay within the limit and a full phone refuses new drafts without losing old ones-/
def DraftsWithinLimit (config : VisitorConfig) (draftsBefore draftsAfter : List Draft) (newDraftAccepted : Bool) : Prop :=
  let pendingBefore : List Draft := draftsBefore.filter (fun draft => draft.draftState != .refused)
  let pendingAfter : List Draft := draftsAfter.filter (fun draft => draft.draftState != .refused)
  let withinLimit : Prop := pendingAfter.length ≤ config.maxPendingDrafts.val
  let limitReached : Prop := config.maxPendingDrafts.val ≤ pendingBefore.length
  let newRefused : Prop := newDraftAccepted = false
  let pendingKept : Prop := ∀ draft ∈ pendingBefore, draft ∈ draftsAfter
  let fullPhoneHandled : Prop := limitReached → newRefused ∧ pendingKept
  withinLimit ∧ fullPhoneHandled

/-<proposition>drafts for a chat the visitor no longer belongs to are refused-/
def RemovedVisitorDraftsRefused (visitor : Visitor) (removedChatId : ChatId) (draftsAfter : List Draft) : Prop :=
  let visitorRemoved : Prop := removedChatId ∉ visitor.memberChatIds
  let chatDrafts : List Draft := draftsAfter.filter (fun draft => draft.chatId == removedChatId)
  let everyDraftRefused : Prop := ∀ draft ∈ chatDrafts, draft.draftState = .refused
  visitorRemoved → everyDraftRefused

end SharedChatVisitor
