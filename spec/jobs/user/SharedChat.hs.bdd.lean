import io.Relay
import io.CryptoWindow

open Lean
namespace Spec.SharedChat

private def chatConfig (seats silenceMs : Nat) (historyShared : Bool) : Json :=
  json% {max_members_including_owner: $(seats), max_message_length: 2000,
    undelivered_retention_ms: 600000, host_silence_ms: $(silenceMs), heartbeat_ms: 2000, new_members_see_history: $(historyShared)}

private def chatPath (chat : String) : String := "/api/host/chats/" ++ chat

private def openChat (owner : Host) (relay admin : String) (config : Json) : IO String := do
  let created ← owner.api "POST" "/api/host/chats" (json% {relay: $(relay), token: $(admin), name: "Review", config: $(config)}) 201
  IO.ofExcept <| stringField created "id"

private def chatOf (host : Host) (chat : String) : IO Json := host.api "GET" (chatPath chat)

private def selfIn (host : Host) (chat : String) : IO String := do
  IO.ofExcept <| stringField (← chatOf host chat) "me"

private def requestSeat (owner : Host) (chat : String) : IO Json := do
  let invited ← owner.api "POST" (chatPath chat ++ "/invite") (json% {}) 201
  IO.ofExcept <| invited.getObjVal? "invitation"

private def askToJoin (guest : Host) (invitation : Json) (name : String) : IO Json := do
  let waiting ← guest.api "POST" "/api/host/chats/join" (json% {invitation: $(invitation), name: $(name)}) 202
  IO.ofExcept <| fieldsMatch waiting (json% {state: "waiting"})
  return waiting

private def joinRequest (owner : Host) (chat name : String) : IO Json :=
  untilSome s!"the join request from {name}" (limit := 180) do
    let members ← IO.ofExcept <| (← chatOf owner chat).getObjValAs? (Array Json) "members"
    return members.find? fun member =>
      (stringField member "name").toOption == some name && (stringField member "state").toOption == some "invited"

private def stateOf (host : Host) (chat member : String) : IO (Option String) := do
  let reply ← request host.url "GET" (chatPath chat)
  if reply.status != 200 then return none
  let some page := (Json.parse reply.body).toOption | return none
  let some members := (page.getObjValAs? (Array Json) "members").toOption | return none
  let some record := members.find? (fun item => (stringField item "host").toOption == some member) | return none
  return (stringField record "state").toOption

private def admit (owner guest : Host) (chat name : String) : IO String := do
  let waiting ← askToJoin guest (← requestSeat owner chat) name
  let code ← IO.ofExcept <| stringField waiting "code"
  let host ← IO.ofExcept <| stringField (← joinRequest owner chat name) "host"
  let accepted ← owner.api "POST" (chatPath chat ++ "/accept") (json% {host: $(host), code: $(code)})
  IO.ofExcept <| fieldsMatch accepted (json% {state: "joined"})
  discard <| untilSome s!"{name} to see the chat as joined" (limit := 180) do
    return if (← stateOf guest chat host) == some "joined" then some () else none
  return host

private def leadOf (host : Host) (chat : String) : IO (Option Json) := do
  let reply ← request host.url "GET" (chatPath chat)
  if reply.status != 200 then return none
  let some page := (Json.parse reply.body).toOption | return none
  let some lead := (page.getObjVal? "lead").toOption | return none
  return if lead == Json.null then none else some lead

private def awaitLead (host : Host) (chat leader : String) : IO Json :=
  untilSome s!"{leader} to lead the chat" (limit := 180) do
    let some lead ← leadOf host chat | return none
    return if (stringField lead "host").toOption == some leader then some lead else none

private def post (host : Host) (chat text : String) : IO Json :=
  host.api "POST" (chatPath chat ++ "/messages") (json% {text: $(text)}) 202

private def thread (host : Host) (chat : String) : IO (Array Json) := do
  let page ← host.api "GET" (chatPath chat ++ "/messages")
  IO.ofExcept <| page.getObjValAs? (Array Json) "messages"

private def textsOf (messages : Array Json) : Except String (List String) := do
  let texts ← messages.mapM (fun item => stringField item "text")
  return texts.toList

private def awaitThread (host : Host) (chat : String) (texts : List String) : IO (Array Json) :=
  untilSome s!"{texts} in the chat" (limit := 180) do
    let messages ← thread host chat
    let seen := messages.filterMap (fun item => (stringField item "text").toOption)
    return if texts.all seen.contains then some messages else none

private def inOneOrder (messages : Array Json) (texts : List String) : Except String Unit := do
  let ids ← messages.mapM (fun item => item.getObjVal? "id")
  let sequences ← messages.mapM (fun item => item.getObjValAs? Nat "sequence")
  requireThat "the chat is out of order" ((← textsOf messages) == texts)
  requireThat "a message appears twice" (ids.toList.eraseDups.length == ids.size)
  requireThat "sequence numbers do not count up from zero" (sequences.toList == List.range sequences.size)

/-- Given a lead host and a member who both hold two confirmed messages
When the lead stops and stays silent past the silence time
Then the member's own new message stays pending until it is confirmed, the member takes the lead in a higher term,
and the confirmed messages still come first, in order, once each
Checks: LeadershipFollowsRules, PassiveWaitsForLead, ConfirmedHistoryPreserved, SameOrderForEveryone, DeliveredOnce -/
def takeOverWhenTheLeadGoesSilent : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun memberDir =>
    withCryptoHost memberDir fun member => do
      let confirmed := ["plan", "budget"]
      let (chat, first, firstLead) ← withCryptoHost ownerDir fun owner => do
        let chat ← openChat owner relay admin (chatConfig 2 10000 true)
        let first ← selfIn owner chat
        discard <| admit owner member chat "Sam"
        let firstLead ← awaitLead member chat first
        for text in confirmed do discard <| post owner chat text
        discard <| awaitThread member chat confirmed
        return (chat, first, firstLead)
      let away := "while the lead is away"
      let waiting ← post member chat away
      IO.ofExcept <| fieldsMatch waiting (json% {status: "pending"})
      let early ← IO.ofExcept <| textsOf (← thread member chat)
      IO.ofExcept <| requireThat "a passive host stored a message before confirmation" (!early.contains away)
      let second ← selfIn member chat
      let lead ← awaitLead member chat second
      let history ← thread member chat
      IO.ofExcept do
        requireThat "the old lead still leads" (second != first)
        requireThat "the takeover did not start a new term"
          ((← firstLead.getObjValAs? Nat "term") < (← lead.getObjValAs? Nat "term"))
        requireThat "a lead change lost confirmed history" (confirmed.length ≤ history.size)
        inOneOrder (history.extract 0 confirmed.length) confirmed

/-- Given a lead host and a member that both went offline
When the member comes back alone and later the old lead comes back too
Then the member leads, the returning host follows it in the same term, and a message from the returning host
is pending until the member confirms it
Checks: LeadershipFollowsRules, AtMostOneLead, PassiveWaitsForLead -/
def keepTheNewLeadWhenTheOldOneReturns : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun memberDir => do
    let (chat, first, second) ← withCryptoHost ownerDir fun owner => withCryptoHost memberDir fun member => do
      let chat ← openChat owner relay admin (chatConfig 2 10000 true)
      let first ← selfIn owner chat
      let second ← admit owner member chat "Sam"
      discard <| awaitLead member chat first
      return (chat, first, second)
    withCryptoHost memberDir fun member => do
      let lead ← awaitLead member chat second
      withCryptoHost ownerDir fun owner => do
        let followed ← awaitLead owner chat second
        let still ← awaitLead member chat second
        IO.ofExcept do
          requireThat "the returning host took the lead back" (first != second)
          fieldsMatch followed (json% {term: $(← lead.getObjVal? "term")})
          fieldsMatch still (json% {term: $(← lead.getObjVal? "term")})
        let back := "back again"
        let waiting ← post owner chat back
        IO.ofExcept <| fieldsMatch waiting (json% {status: "pending"})
        discard <| awaitThread owner chat [back]
        discard <| awaitThread member chat [back]

/-- Given an owner with one free seat and a guest holding the only invitation
When the owner tries a second invitation, accepts with the wrong code, then with the right code,
and a stranger reuses the same invitation
Then the open invitation holds the seat, the wrong code keeps the guest invited, the right code joins the guest,
and the stranger is refused and never becomes a member
Checks: JoinRequiresInvitation, JoinRequiresMatchingCode, MembersWithinLimit, MemberStateFollowsLifecycle -/
def joinOnlyByInvitationWithTheMatchingCode : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun guestDir => IO.FS.withTempDir fun strangerDir =>
    withCryptoHost ownerDir fun owner => withCryptoHost guestDir fun guest => withCryptoHost strangerDir fun stranger => do
      let chat ← openChat owner relay admin (chatConfig 2 10000 true)
      let invitation ← requestSeat owner chat
      let noSeat ← request owner.url "POST" (chatPath chat ++ "/invite") (json% {})
      IO.ofExcept <| requireThat "an open invitation did not hold its seat" (noSeat.status == 409)
      let waiting ← askToJoin guest invitation "Sam"
      let code ← IO.ofExcept <| stringField waiting "code"
      let host ← IO.ofExcept <| stringField (← joinRequest owner chat "Sam") "host"
      let mismatch ← request owner.url "POST" (chatPath chat ++ "/accept") (json% {host: $(host), code: $(code ++ "0")})
      IO.ofExcept <| requireThat "a wrong code was accepted" (mismatch.status == 409)
      IO.ofExcept <| requireThat "a wrong code changed the guest" ((← stateOf owner chat host) == some "invited")
      let accepted ← owner.api "POST" (chatPath chat ++ "/accept") (json% {host: $(host), code: $(code)})
      IO.ofExcept <| fieldsMatch accepted (json% {state: "joined"})
      discard <| untilSome "the guest to join" (limit := 180) do
        return if (← stateOf guest chat host) == some "joined" then some () else none
      let reused ← askToJoin stranger invitation "Lee"
      let asked ← IO.ofExcept <| stringField reused "request"
      discard <| untilSome "the reused invitation to be refused" (limit := 180) do
        let state ← IO.ofExcept <| stringField (← stranger.api "GET" ("/api/host/chats/join/" ++ asked)) "state"
        return if state == "refused" then some () else none
      let members ← IO.ofExcept <| (← chatOf owner chat).getObjValAs? (Array Json) "members"
      let names := members.filterMap (fun item => (stringField item "name").toOption)
      IO.ofExcept <| requireThat "a reused invitation added a member" (!names.contains "Lee")

/-- Given a lead host and a joined member who already holds one message
When the member goes offline, the lead sends three messages, and the member comes back well within retention
Then the member gets every message once, in the lead's order
Checks: EventuallyDelivered, UndeliveredKeptWithinRetention, DeliveredOnce, SameOrderForEveryone -/
def catchUpAfterComingBackWithinRetention : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun memberDir =>
    withCryptoHost ownerDir fun owner => do
      let before := "before the break"
      let chat ← withCryptoHost memberDir fun member => do
        let chat ← openChat owner relay admin (chatConfig 2 10000 true)
        discard <| admit owner member chat "Sam"
        discard <| post owner chat before
        discard <| awaitThread member chat [before]
        return chat
      let away := ["agenda", "minutes", "actions"]
      for text in away do discard <| post owner chat text
      discard <| awaitThread owner chat away
      withCryptoHost memberDir fun member => do
        let caughtUp ← awaitThread member chat (before :: away)
        IO.ofExcept <| inOneOrder caughtUp (before :: away)

private def newMemberThread (historyShared : Bool) (early late : String) (expected : List String) : IO (Array Json) :=
  withRelay fun relay admin => IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun memberDir =>
    withCryptoHost ownerDir fun owner => withCryptoHost memberDir fun member => do
      let chat ← openChat owner relay admin (chatConfig 2 10000 historyShared)
      discard <| post owner chat early
      discard <| awaitThread owner chat [early]
      discard <| admit owner member chat "Sam"
      discard <| post owner chat late
      awaitThread member chat expected

/-- Given a chat with one message sent before a new member joins
When the member joins and the lead sends one more message, once with history shared and once without
Then with history shared the member gets both messages in order, and without it only the newer one
Checks: EventuallyDelivered -/
def showOldMessagesOnlyWhenHistoryIsShared : IO Unit := do
  let early := "before you joined"
  let late := "after you joined"
  let shared ← newMemberThread true early late [early, late]
  IO.ofExcept <| inOneOrder shared [early, late]
  let unshared ← newMemberThread false early late [late]
  IO.ofExcept do requireThat "a new member saw history the chat does not share" ((← textsOf unshared) == [late])

end Spec.SharedChat
