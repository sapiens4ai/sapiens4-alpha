import Std

namespace SharedChat

/-
<?why>let a few people and their sapis talk in one shared chat
<?what>members join by invitation messages reach everyone in one order and one lead host runs the sapis
<?how>the first available host in line leads passive hosts wait and the relay sees only sealed messages
-/

abbrev Timestamp := Nat

abbrev Msec := Nat

abbrev Length := Nat

abbrev Sequence := Nat

abbrev HostId := String

abbrev MessageId := String

abbrev PairingCode := String

abbrev TextDigest := String

abbrev InvitationId := String

abbrev LeadTerm := Nat

structure ChatConfig where
  maxMembersIncludingOwner : {value : Length // 1 < value}
  maxMessageLength : {value : Length // 0 < value}
  undeliveredRetentionMs : {value : Msec // 0 < value}
  hostSilenceMs : {value : Msec // 0 < value}
  newMembersSeeHistory : Bool

inductive MemberState where
  | invited
  | joined
  | left
  deriving DecidableEq

inductive AuthorKind where
  | human
  | sapi
  deriving DecidableEq

structure Member where
  hostId : HostId
  isOwner : Bool
  isVisitor : Bool
  memberState : MemberState
  registeredAtMs : Timestamp
  lastSeenAtMs : Timestamp
  invitationId : Option InvitationId

structure ChatMessage where
  messageId : MessageId
  authorHostId : HostId
  authorKind : AuthorKind
  textLength : Length
  textDigest : TextDigest
  sequence : Sequence

/-<proposition>a host is silent when no sign of life arrives within the silence time-/
def HostSilent (config : ChatConfig) (nowMs : Timestamp) (host : Member) : Prop :=
  let silenceDeadlineMs : Timestamp := host.lastSeenAtMs + config.hostSilenceMs.val
  silenceDeadlineMs ≤ nowMs

/-<proposition>a member can lead only as a joined host that is not silent and never as a visitor-/
def HostAvailable (config : ChatConfig) (nowMs : Timestamp) (host : Member) : Prop :=
  let joinedHost : Prop := host.memberState = .joined ∧ host.isVisitor = false
  joinedHost ∧ ¬ HostSilent config nowMs host

/-<proposition>the first in line is the earliest registered available host with ties to the smaller host id-/
def FirstInLine (config : ChatConfig) (nowMs : Timestamp) (members : List Member) (candidate : Member) : Prop :=
  let candidateAvailable : Prop := candidate ∈ members ∧ HostAvailable config nowMs candidate
  let registeredEarlier : Member → Prop := fun other => candidate.registeredAtMs < other.registeredAtMs
  let winsTie : Member → Prop := fun other => candidate.registeredAtMs = other.registeredAtMs ∧ ¬ other.hostId < candidate.hostId
  let aheadOf : Member → Prop := fun other => registeredEarlier other ∨ winsTie other
  let aheadOfEveryAvailable : Prop := ∀ other ∈ members, HostAvailable config nowMs other → aheadOf other
  candidateAvailable ∧ aheadOfEveryAvailable

/-<proposition>no member is available-/
def NobodyAvailable (config : ChatConfig) (nowMs : Timestamp) (members : List Member) : Prop :=
  ∀ member ∈ members, ¬ HostAvailable config nowMs member

/-<proposition>both leads are the same host or both are absent-/
def SameLead (leadBefore leadAfter : Option Member) : Prop :=
  leadBefore.map (fun lead => lead.hostId) = leadAfter.map (fun lead => lead.hostId)

/-<proposition>the chat has exactly one owner-/
def OneOwner (members : List Member) : Prop :=
  let owners : List Member := members.filter (fun member => member.isOwner)
  owners.length = 1

/-<proposition>one membership record per host-/
def UniqueMemberIdentity (members : List Member) : Prop :=
  let hostIds : List HostId := members.map (fun member => member.hostId)
  hostIds.Nodup

/-<proposition>seated members including the owner stay within the limit-/
def MembersWithinLimit (config : ChatConfig) (members : List Member) : Prop :=
  let seatedMembers : List Member := members.filter (fun member => member.memberState != .left)
  seatedMembers.length ≤ config.maxMembersIncludingOwner.val

/-<proposition>only the owner joins uninvited-/
def JoinRequiresInvitation (memberBefore : Option Member) (memberAfter : Member) : Prop :=
  let joinedNotOwner : Prop := memberAfter.memberState = .joined ∧ memberAfter.isOwner = false
  let invitedOrJoinedBefore : Prop := ∃ member, memberBefore = some member ∧ member.memberState ≠ .left
  joinedNotOwner → invitedOrJoinedBefore

/-<proposition>joining needs the same pairing code on both hosts-/
def JoinRequiresMatchingCode (memberBefore memberAfter : Member) (ownerCode joinerCode : PairingCode) : Prop :=
  let becameJoined : Prop := memberBefore.memberState = .invited ∧ memberAfter.memberState = .joined
  let codesMatch : Prop := ownerCode = joinerCode
  becameJoined → codesMatch

/-<proposition>an invitation admits at most one host-/
def InvitationUsedOnce (members : List Member) (invitationId : InvitationId) : Prop :=
  let admittedByInvitation : List Member := members.filter (fun member => member.invitationId == some invitationId)
  admittedByInvitation.length ≤ 1

/-<proposition>members go invited to joined or to left-/
def MemberStateFollowsLifecycle (memberStateBefore memberStateAfter : MemberState) : Prop :=
  let stateUnchanged : Prop := memberStateAfter = memberStateBefore
  let invitationAccepted : Prop := memberStateBefore = .invited ∧ memberStateAfter = .joined
  let memberDeparted : Prop := memberStateBefore ≠ .left ∧ memberStateAfter = .left
  stateUnchanged ∨ invitationAccepted ∨ memberDeparted

/-<proposition>only the owner can remove another member-/
def OnlyOwnerRemoves (remover removedBefore removedAfter : Member) : Prop :=
  let removedSomeoneElse : Prop := removedBefore.hostId ≠ remover.hostId
  let memberRemoved : Prop := removedBefore.memberState ≠ .left ∧ removedAfter.memberState = .left
  let otherMemberRemoved : Prop := removedSomeoneElse ∧ memberRemoved
  let removerIsOwner : Prop := remover.isOwner = true
  otherMemberRemoved → removerIsOwner

/-<proposition>messages come from joined humans or lead host sapis-/
def PostAllowed (authorHost : Member) (message : ChatMessage) (leadHostId : HostId) : Prop :=
  let authorMatches : Prop := authorHost.hostId = message.authorHostId
  let fromJoinedHuman : Prop := message.authorKind = .human ∧ authorHost.memberState = .joined
  let fromLeadSapi : Prop := message.authorKind = .sapi ∧ message.authorHostId = leadHostId
  let allowedAuthor : Prop := fromJoinedHuman ∨ fromLeadSapi
  authorMatches ∧ allowedAuthor

/-<proposition>text stays within the length limit-/
def MessageWithinLength (config : ChatConfig) (message : ChatMessage) : Prop :=
  message.textLength ≤ config.maxMessageLength.val

/-<proposition>no message appears twice-/
def DeliveredOnce (memberHistory : List ChatMessage) : Prop :=
  let messageIds : List MessageId := memberHistory.map (fun message => message.messageId)
  messageIds.Nodup

/-<proposition>everyone keeps the lead order-/
def SameOrderForEveryone (leadHistory memberHistory : List ChatMessage) : Prop :=
  let leadSequences : List Sequence := leadHistory.map (fun message => message.sequence)
  let leadNumbersInOrder : Prop := leadSequences = List.range leadHistory.length
  let memberKeepsLeadOrder : Prop := memberHistory.Sublist leadHistory
  leadNumbersInOrder ∧ memberKeepsLeadOrder

/-<proposition>undelivered messages are kept within retention-/
def UndeliveredKeptWithinRetention (config : ChatConfig) (nowMs storedAtMs : Timestamp) (messageKeptForMember : Bool) : Prop :=
  let withinRetention : Prop := nowMs < storedAtMs + config.undeliveredRetentionMs.val
  let messageKept : Prop := messageKeptForMember = true
  withinRetention → messageKept

/-<proposition>eligible members online within retention get every message-/
def EventuallyDelivered (config : ChatConfig) (acceptedAtMs onlineAtMs : Timestamp) (memberWhenAccepted memberNow : Member) (delivered : Bool) : Prop :=
  let joinedNow : Prop := memberNow.memberState = .joined
  let joinedWhenAccepted : Prop := memberWhenAccepted.memberState = .joined
  let historyShared : Prop := config.newMembersSeeHistory = true
  let eligible : Prop := joinedNow ∧ (joinedWhenAccepted ∨ historyShared)
  let onlineInTime : Prop := onlineAtMs < acceptedAtMs + config.undeliveredRetentionMs.val
  let deliveryDue : Prop := eligible ∧ onlineInTime
  let deliveryDone : Prop := delivered = true
  deliveryDue → deliveryDone

/-<proposition>at most one lead at a time-/
def AtMostOneLead (members : List Member) (holdsLead : Member → Bool) : Prop :=
  let leaders : List Member := members.filter holdsLead
  leaders.length ≤ 1

/-<proposition>no available host means no lead-/
def NoLeadWhenAllOffline (config : ChatConfig) (nowMs : Timestamp) (members : List Member) (lead : Option Member) : Prop :=
  NobodyAvailable config nowMs members → lead = none

/-<proposition>an available lead stays else the first in line leads-/
def LeadershipFollowsRules (config : ChatConfig) (nowMs : Timestamp) (members : List Member) (leadBefore leadAfter : Option Member) : Prop :=
  let leadBeforeActive : Prop := ∃ lead, leadBefore = some lead ∧ HostAvailable config nowMs lead
  let activeLeadKept : Prop := leadBeforeActive → SameLead leadBefore leadAfter
  let newLeadFirstInLine : Prop := ¬ leadBeforeActive → ∀ lead, leadAfter = some lead → FirstInLine config nowMs members lead
  let leadWhenPossible : Prop := ¬ NobodyAvailable config nowMs members → leadAfter.isSome = true
  activeLeadKept ∧ newLeadFirstInLine ∧ leadWhenPossible

/-<proposition>a new lead gets a higher term and a kept lead keeps its term-/
def LeadTermRises (leadBefore leadAfter : Option Member) (termBefore termAfter : LeadTerm) : Prop :=
  let leadChanged : Prop := ¬ SameLead leadBefore leadAfter
  let termRaised : Prop := termBefore < termAfter
  let termKept : Prop := termAfter = termBefore
  let changeRaisesTerm : Prop := leadChanged → termRaised
  let keepKeepsTerm : Prop := ¬ leadChanged → termKept
  changeRaisesTerm ∧ keepKeepsTerm

/-<proposition>an action carrying an older lead term is refused-/
def StaleTermRefused (currentTerm actionTerm : LeadTerm) (actionAccepted : Bool) : Prop :=
  let staleAction : Prop := actionTerm < currentTerm
  let actionRefused : Prop := actionAccepted = false
  staleAction → actionRefused

/-<proposition>lead changes keep confirmed history-/
def ConfirmedHistoryPreserved (leadBefore leadAfter : Option Member) (confirmedBefore confirmedAfter : List ChatMessage) : Prop :=
  let leadChanged : Prop := ¬ SameLead leadBefore leadAfter
  let historyKept : Prop := confirmedBefore.IsPrefix confirmedAfter
  leadChanged → historyKept

/-<proposition>passive hosts report and store only after lead confirmation-/
def PassiveWaitsForLead (hostId leadHostId : HostId) (leadConfirmed reportedSent storedBeforeConfirmation : Bool) : Prop :=
  let hostPassive : Prop := hostId ≠ leadHostId
  let reportFollowsConfirmation : Prop := reportedSent = true → leadConfirmed = true
  let noEarlyCopy : Prop := storedBeforeConfirmation = false
  let passiveWaits : Prop := reportFollowsConfirmation ∧ noEarlyCopy
  hostPassive → passiveWaits

/-<proposition>a mentioned sapi replies to every joined member-/
def MentionedSapiRepliesToAll (members : List Member) (sapiMentioned replyProduced : Bool) (replyRecipients : List HostId) : Prop :=
  let joinedMembers : List Member := members.filter (fun member => member.memberState == .joined)
  let joinedHostIds : List HostId := joinedMembers.map (fun member => member.hostId)
  let mentioned : Prop := sapiMentioned = true
  let replied : Prop := replyProduced = true
  let everyJoinedReceives : Prop := ∀ hostId ∈ joinedHostIds, hostId ∈ replyRecipients
  let replyReachesAll : Prop := replied ∧ everyJoinedReceives
  mentioned → replyReachesAll

/-<proposition>the relay never reads message text-/
def RelaySeesOnlySealedMessages (relayCanReadText : Bool) : Prop :=
  relayCanReadText = false

end SharedChat
