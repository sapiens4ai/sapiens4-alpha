import io.Relay
import io.CryptoWindow

open Lean
namespace Spec.SharedChatVisitor

private def chatConfig : Json :=
  json% {max_members_including_owner: 2, max_message_length: 2000,
    undelivered_retention_ms: 600000, host_silence_ms: 10000, heartbeat_ms: 2000, new_members_see_history: true}

private def chatPath (chat : String) : String := "/api/host/chats/" ++ chat

private def openChat (owner : Host) (relay admin : String) : IO String := do
  let created ← owner.api "POST" "/api/host/chats" (json% {relay: $(relay), token: $(admin), name: "Review", config: $(chatConfig)}) 201
  IO.ofExcept <| stringField created "id"

private def thread (host : Host) (chat : String) : IO (Array Json) := do
  let page ← host.api "GET" (chatPath chat ++ "/messages")
  IO.ofExcept <| page.getObjValAs? (Array Json) "messages"

private def textsOf (items : Array Json) : Except String (List String) := do
  let texts ← items.mapM (fun item => stringField item "text")
  return texts.toList

private def awaitThread (host : Host) (chat : String) (texts : List String) (limit : Nat := 180) : IO (List String) :=
  untilSome s!"{texts} in the chat" (limit := limit) do
    let shown ← IO.ofExcept <| textsOf (← thread host chat)
    return if texts.all shown.contains then some shown else none

private def chatsOf (phone : CryptoWindow) : IO (List String) := do
  let shown ← phone (json% {operation: "visitor_chats"})
  let chats ← IO.ofExcept <| shown.getObjValAs? (Array String) "chats"
  return chats.toList

private def draftsOf (phone : CryptoWindow) (chat : String) : IO (Array Json) := do
  let listed ← phone (json% {operation: "visitor_drafts", chat: $(chat)})
  IO.ofExcept <| listed.getObjValAs? (Array Json) "drafts"

private def statesOf (drafts : Array Json) : Except String (List String) := do
  let states ← drafts.mapM (fun draft => stringField draft "state")
  return states.toList

private def write (phone : CryptoWindow) (chat text : String) : IO Json :=
  phone (json% {operation: "visitor_post", chat: $(chat), text: $(text)})

private def writeDraft (phone : CryptoWindow) (chat text : String) : IO Unit := do
  let posted ← write phone chat text
  IO.ofExcept do
    fieldsMatch posted (json% {accepted: true})
    fieldsMatch (← posted.getObjVal? "draft") (json% {state: "waiting", text: $(text)})

private def writingOrdersRise (drafts : Array Json) : Except String Unit := do
  let orders ← drafts.mapM (fun draft => draft.getObjValAs? Nat "writing_order")
  let pairs := orders.toList.zip orders.toList.tail
  requireThat "drafts are not in writing order" (pairs.all fun (earlier, later) => decide (earlier < later))

private def awaitNoDrafts (phone : CryptoWindow) (chat : String) : IO Unit :=
  untilSome "sent drafts to leave the phone" (limit := 180) do
    return if (← draftsOf phone chat).isEmpty then some () else none

private def admitVisitor (owner : Host) (phone : CryptoWindow) (chat : String) : IO String := do
  let invited ← owner.api "POST" (chatPath chat ++ "/invite") (json% {}) 201
  let invitation ← IO.ofExcept <| invited.getObjVal? "invitation"
  let waiting ← phone (json% {operation: "visitor_join", invitation: $(invitation), name: "Visitor"})
  let code ← IO.ofExcept do
    fieldsMatch waiting (json% {state: "waiting"})
    stringField waiting "code"
  let asked ← untilSome "the visitor's join request" (limit := 180) do
    let members ← IO.ofExcept <| (← owner.api "GET" (chatPath chat)).getObjValAs? (Array Json) "members"
    return members.find? fun member =>
      (stringField member "name").toOption == some "Visitor" && (stringField member "state").toOption == some "invited"
  let visitor ← IO.ofExcept <| stringField asked "host"
  let accepted ← owner.api "POST" (chatPath chat ++ "/accept") (json% {host: $(visitor), code: $(code)})
  IO.ofExcept <| fieldsMatch accepted (json% {state: "joined"})
  discard <| untilSome "the visitor to see the chat" (limit := 180) do
    return if (← chatsOf phone).contains chat then some () else none
  return visitor

/-- Given a visitor who joined a chat whose only host is now offline
When the visitor writes three messages and waits
Then each one starts as a waiting draft, none is lost while no host is online,
and once the host is back all three reach the chat promptly in writing order and leave the phone
Checks: VisitorPostStartsAsDraft, DraftsKeptWhileNoHostOnline, DraftsSentWhenHostOnline, DraftsKeepWritingOrder -/
def keepDraftsOfflineThenSendThemInOrder : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun pageDir =>
    withHost pageDir fun page => withCryptoSession page fun phone => do
      let chat ← withCryptoHost ownerDir fun owner => do
        let chat ← openChat owner relay admin
        discard <| admitVisitor owner phone chat
        return chat
      let written := ["first note", "second note", "third note"]
      for text in written do writeDraft phone chat text
      IO.sleep 3000
      let held ← draftsOf phone chat
      IO.ofExcept do
        requireThat "a draft was lost while no host was online" ((← statesOf held) == List.replicate written.length "waiting")
        requireThat "drafts changed order on the phone" ((← textsOf held) == written)
        writingOrdersRise held
      withCryptoHost ownerDir fun owner => do
        let shown ← awaitThread owner chat written (limit := 40)
        IO.ofExcept <| requireThat "drafts reached the chat out of writing order" ((shown.filter written.contains) == written)
        awaitNoDrafts phone chat

/-- Given a visitor holding five waiting drafts while its host is offline
When the host comes back, stops as soon as the first draft arrives, and comes back again
Then every draft is in the chat exactly once, in writing order, and no draft is left on the phone
Checks: DraftSentOnce, DraftsKeepWritingOrder -/
def confirmEachDraftOnlyOnce : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun pageDir =>
    withHost pageDir fun page => withCryptoSession page fun phone => do
      let chat ← withCryptoHost ownerDir fun owner => do
        let chat ← openChat owner relay admin
        discard <| admitVisitor owner phone chat
        return chat
      let firstNote := "note one"
      let written := [firstNote, "note two", "note three", "note four", "note five"]
      for text in written do writeDraft phone chat text
      withCryptoHost ownerDir fun owner => discard <| awaitThread owner chat [firstNote]
      withCryptoHost ownerDir fun owner => do
        let shown ← awaitThread owner chat written
        IO.ofExcept <| requireThat "a draft was confirmed twice or out of order" ((shown.filter written.contains) == written)
        awaitNoDrafts phone chat

/-- Given a visitor whose phone allows two pending drafts and whose host is offline
When the visitor writes two drafts and then a third
Then the third is refused, the first two stay waiting in writing order,
and once the host is back only the first two reach the chat
Checks: DraftsWithinLimit, DraftsKeptWhileNoHostOnline -/
def refuseANewDraftWhenThePhoneIsFull : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun pageDir =>
    withHost pageDir fun page => withCryptoSession page fun phone => do
      discard <| phone (json% {operation: "visitor_configure", max_pending_drafts: 2})
      let chat ← withCryptoHost ownerDir fun owner => do
        let chat ← openChat owner relay admin
        discard <| admitVisitor owner phone chat
        return chat
      let kept := ["kept one", "kept two"]
      let extra := "one too many"
      for text in kept do writeDraft phone chat text
      let refused ← write phone chat extra
      IO.ofExcept <| fieldsMatch refused (json% {accepted: false})
      let held ← draftsOf phone chat
      IO.ofExcept do
        requireThat "a full phone lost or changed a draft" ((← textsOf held) == kept)
        requireThat "a kept draft stopped waiting" ((← statesOf held) == List.replicate kept.length "waiting")
        writingOrdersRise held
      withCryptoHost ownerDir fun owner => do
        let shown ← awaitThread owner chat kept
        IO.ofExcept do
          requireThat "kept drafts reached the chat out of order" ((shown.filter kept.contains) == kept)
          requireThat "a refused draft reached the chat" (!shown.contains extra)
        awaitNoDrafts phone chat

/-- Given a visitor who joined a chat whose owner is online
When the owner removes the visitor and the visitor writes to that chat
Then the chat disappears from the phone, every draft for it ends refused, and none reaches the chat
Checks: RemovedVisitorDraftsRefused, VisitorReadsOnlyMemberChats -/
def refuseDraftsOfARemovedVisitor : IO Unit := withRelay fun relay admin =>
  IO.FS.withTempDir fun ownerDir => IO.FS.withTempDir fun pageDir =>
    withHost pageDir fun page => withCryptoSession page fun phone =>
      withCryptoHost ownerDir fun owner => do
        let chat ← openChat owner relay admin
        let visitor ← admitVisitor owner phone chat
        let removed ← owner.api "POST" (chatPath chat ++ "/remove") (json% {host: $(visitor)})
        IO.ofExcept <| fieldsMatch removed (json% {state: "left"})
        let late := "written after removal"
        discard <| write phone chat late
        discard <| untilSome "the chat to leave the phone" (limit := 180) do
          return if (← chatsOf phone).contains chat then none else some ()
        discard <| untilSome "drafts for the removed chat to be refused" (limit := 180) do
          let states ← IO.ofExcept <| statesOf (← draftsOf phone chat)
          return if states.all (· == "refused") then some () else none
        let shown ← IO.ofExcept <| textsOf (← thread owner chat)
        IO.ofExcept <| requireThat "a removed visitor's draft reached the chat" (!shown.contains late)

end Spec.SharedChatVisitor
