## wkb-lsp -- language servers for wkbenchless: completion as you type.
##
## Typing never waits for a server. An edit only marks a request due; once
## typing pauses (gLspDelay) the buffer goes to the server and the request is
## left running; its reply is picked up on the editor's tick and shown only if
## the word being typed still matches. A server starts in the background the
## first time its language is edited (R takes a second or two to load) and,
## if it cannot start, is not tried again on every keystroke -- the status bar
## says why once, and M-x complete (C-Space) tries again.
##
## Servers, by the buffer's language:
##   r       R --no-echo -e 'languageserver::run()'   install.packages("languageserver")
##   python  pylsp                                     pip install python-lsp-server
##   nim     nimlangserver                             nimble install nimlangserver
## Register more from a package or config with `gLspServers["lang"] = "cmd"`.

import wkbcore
import std/[json, strutils, os, tables, times]

var
  gLspServers*: Table[string, string]   ## language -> server command
  gLspDelay* = 0.15                     ## seconds of no typing before asking
  clients: Table[string, LspClient]     ## running (or starting) servers
  failedAt: Table[string, float]        ## language -> when its server failed
  editSerial = 0               ## bumps on every edit: an older reply is dropped
  editedAt = 0.0               ## when the last edit happened (0 = no request due)
  inFlight = -1                ## id of the completion request awaiting a reply
  inFlightLang = ""
  inFlightAt = 0.0
  asked: tuple[serial, line: int]   ## the state that request was made for
  items: seq[string]           ## the server's last list, refiltered as you type

proc defaultServers() =
  gLspServers["nim"] = "nimlangserver"
  gLspServers["python"] = "pylsp"
  # the shell runs it on POSIX, so the R expression must be quoted
  gLspServers["r"] =
    when defined(windows): "R --no-echo -e languageserver::run()"
    else: "R --no-echo -e 'languageserver::run()'"

proc installHint(lang: string): string =
  case lang
  of "r": "in R: install.packages(\"languageserver\")"
  of "python": "pip install python-lsp-server"
  of "nim": "nimble install nimlangserver"
  else: "install it, or set gLspServers[\"" & lang & "\"]"

proc isWordChar(c: char): bool = c in {'a'..'z', 'A'..'Z', '0'..'9', '_', '.'}

proc wordBeforeCursor(app: App): string =
  let line = app.ed.getLineText(app.ed.currentLine)
  let upto = min(app.ed.currentCol.int, line.len)
  var s = upto
  while s > 0 and isWordChar(line[s - 1]): dec s
  line[s ..< upto]

proc labelsOf(reply: JsonNode): seq[string] =
  ## Completion labels from a reply (a list, or an object with "items").
  let r = if reply != nil: reply{"result"} else: nil
  let list = if r == nil: newJArray()
             elif r.kind == JArray: r
             elif r.kind == JObject and r{"items"} != nil: r{"items"}
             else: newJArray()
  for it in list.getElems:
    let label = it{"label"}.getStr
    if label.len > 0: result.add label

proc matching(all: seq[string]; word: string): seq[string] =
  ## The labels that continue `word` (case-insensitive), not `word` itself.
  let w = word.toLowerAscii
  for label in all:
    if label.toLowerAscii.startsWith(w) and label != word: result.add label

proc show(app: var App; word: string) =
  ## Open (or refresh) the popup with what continues `word`, or close it.
  let list = matching(items, word)
  if list.len == 0:
    app.completionActive = false
    return
  app.completionItems = list
  app.completionPrefix = word
  app.completionSel = 0
  app.completionActive = true

proc docUri(app: App): string =
  if app.filePath.len > 0: uriOf(app.filePath) else: "file:///wkbenchless-scratch"

proc clientFor(app: var App; lang: string; explicit: bool): LspClient =
  ## The server for `lang`, started in the background on first use. A server
  ## that failed is retried only after a minute, or at once when `explicit`.
  let key = lang.toLowerAscii
  if key in clients:
    let c = clients[key]
    if not c.failed: return c
    clients.del key
    failedAt[key] = epochTime()
    app.msg = "lsp: the " & key & " language server stopped -- " & installHint(key)
    return nil
  if not gLspServers.hasKey(key): return nil
  if not explicit and key in failedAt and epochTime() - failedAt[key] < 60: return nil
  let root = if app.filePath.len > 0: parentDir(app.filePath) else: getCurrentDir()
  let c = startLspAsync(gLspServers[key], uriOf(root))
  if c == nil:
    failedAt[key] = epochTime()
    app.msg = "lsp: cannot start the " & key & " language server -- " & installHint(key)
    return nil
  failedAt.del key
  clients[key] = c
  c

proc lspEdited*(app: var App) =
  ## After an edit: narrow the open popup at once (no server needed), and mark
  ## a request due once typing pauses (lspTick). Nothing here waits.
  inc editSerial
  editedAt = epochTime()
  if app.completionActive:
    let word = wordBeforeCursor(app)
    if word.len < 2: app.completionActive = false
    else: show(app, word)

proc lspTick*(app: var App) =
  ## Every editor tick: take replies (shown only if still current), notice a
  ## server that died while starting, and send a request once typing paused.
  for lang, c in clients:
    for m in c.poll():
      if inFlight >= 0 and lang == inFlightLang and m{"id"} != nil and
         m{"id"}.kind == JInt and m{"id"}.getInt == inFlight:
        inFlight = -1
        if asked == (editSerial, app.ed.currentLine.int):
          items = labelsOf(m)
          let word = wordBeforeCursor(app)
          if word.len >= 2: show(app, word)
  if inFlight >= 0 and epochTime() - inFlightAt > 5.0: inFlight = -1   # never answered
  if editedAt == 0.0 or inFlight >= 0 or epochTime() - editedAt < gLspDelay: return
  let word = wordBeforeCursor(app)
  if app.docLang.len == 0 or word.len < 2:
    editedAt = 0.0
    app.completionActive = false
    return
  let c = clientFor(app, app.docLang, explicit = false)
  if c == nil:
    editedAt = 0.0
    return
  if not c.initialized: return              # still starting: ask once it is up
  editedAt = 0.0
  c.syncDoc(docUri(app), app.docLang, app.ed.fullText())
  inFlight = c.sendRequest("textDocument/completion", %*{
    "textDocument": {"uri": docUri(app)},
    "position": {"line": app.ed.currentLine, "character": app.ed.currentCol}})
  inFlightLang = app.docLang.toLowerAscii
  inFlightAt = epochTime()
  asked = (editSerial, app.ed.currentLine.int)

proc lspComplete(app: var App) =
  ## Show completions at the cursor now (C-Space), from the language server
  ## for the file's language; starts it, or retries one that failed. They
  ## also come by themselves as you type.
  if app.docLang.len == 0:
    app.msg = "no LSP language (open a source file)"; return
  let c = clientFor(app, app.docLang, explicit = true)
  if c == nil:
    if not gLspServers.hasKey(app.docLang.toLowerAscii):
      app.msg = "no language server registered for " & app.docLang
    return
  if not c.initialized:
    app.msg = "lsp: the " & app.docLang & " language server is starting -- completions follow"
    editedAt = epochTime() - gLspDelay        # ask as soon as it is up
    return
  c.syncDoc(docUri(app), app.docLang, app.ed.fullText())
  items = c.completion(docUri(app), app.ed.currentLine, app.ed.currentCol)
  let word = wordBeforeCursor(app)
  show(app, word)
  if not app.completionActive: app.msg = "no completions"

proc extend*(app: var App) =
  defaultServers()
  defcommand("complete", "LSP: complete at cursor", lspComplete)
  bindkey("C-Space", "complete")
  addHook("after-edit", proc(a: var App) = lspEdited(a))
  addHook("tick", proc(a: var App) = lspTick(a))
