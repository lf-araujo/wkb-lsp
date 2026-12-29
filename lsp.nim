## wkb-lsp -- language servers for wkbenchless: completion as you type,
## diagnostics, hover, go to definition, references and formatting.
##
## Nothing waits for a server. An edit only marks a request due; once typing
## pauses (gLspDelay) the buffer goes to the server and the request is left
## running; its reply is picked up on the editor's tick and used only if it is
## still about what is on screen. A server starts in the background the first
## time a file of its language is open (R takes a second or two to load) and,
## if it cannot start, is not tried again on every keystroke -- the status bar
## says why once, and any explicit command (C-Space, M-.) tries again.
##
## Keys: C-Space complete, M-. / F12 definition, M-, back, S-F12 references,
## C-c h hover (again: the whole text), C-c = format, M-n / M-p next/previous
## problem; M-x lsp-diagnostics lists them.
##
## Servers, by the buffer's language:
##   r       R --no-echo -e 'languageserver::run()'   install.packages("languageserver")
##   python  pylsp                                     pip install python-lsp-server
##   nim     nimlangserver                             nimble install nimlangserver
## Register more from a package or config with `gLspServers["lang"] = "cmd"`.

import wkbcore
import std/[algorithm, json, strutils, os, tables, times]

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
  gLspSyncDelay* = 0.6         ## seconds of no typing before the server re-checks

type
  Diag* = object
    ## One problem a server reported. 0-based lines; columns in LSP's UTF-16
    ## units (byteCol turns them into bytes of the line).
    line*, col*, endLine*, endCol*: int
    severity*: int             ## 1 error, 2 warning, 3 information, 4 hint
    message*, source*: string
  ReqKind = enum rkDefinition, rkReferences, rkHover, rkFormat
  Pending = object
    kind: ReqKind
    uri, word: string
    serial, line, col: int     ## the state it was asked for
    at: float

var
  diags*: Table[string, seq[Diag]]   ## uri -> what its server last published
  diagSerial = 0               ## bumps when any uri's problems change
  decorated: tuple[uri: string; serial: int; ed: pointer]  ## what the gutter shows
  pending: Table[(string, int), Pending]   ## (language, request id) -> what for
  synced: Table[string, int]   ## uri -> the editSerial its server last got
  syncDue = 0.0                ## when the last edit happened (0 = in sync)
  jumps: seq[tuple[path: string; pos: int]]  ## where M-. left from, for M-,
  caretSeen = (uri: "", line: -1, serial: -1)  ## the problem shown in the status bar
  lastHover: tuple[uri: string; line, col: int; at: float; text: string]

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

proc posParams(app: App): JsonNode =
  ## The caret as LSP wants it: 0-based line, UTF-16 character.
  let line = app.ed.currentLine.int
  %*{"textDocument": {"uri": docUri(app)},
     "position": {"line": line,
                  "character": utf16Col(app.ed.getLineText(line), app.cursorByte)}}

proc projectRoot(app: App): string =
  ## The folder the server sees as its workspace: the nearest one up from the
  ## file that holds a project marker (.git, a .nimble, R's DESCRIPTION, a
  ## pyproject.toml), else the file's own -- so imports across files resolve.
  if app.filePath.len == 0: return getCurrentDir()
  let start = parentDir(app.filePath)
  var d = start
  while d.len > 0:
    if dirExists(d / ".git") or fileExists(d / ".git") or fileExists(d / "DESCRIPTION") or
       fileExists(d / "pyproject.toml") or fileExists(d / "setup.py"):
      return d
    for f in walkFiles(d / "*.nimble"): return d
    let up = parentDir(d)
    if up == d: break
    d = up
  start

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
  let c = startLspAsync(gLspServers[key], uriOf(projectRoot(app)))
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
  syncDue = editedAt
  if app.completionActive:
    let word = wordBeforeCursor(app)
    if word.len < 2: app.completionActive = false
    else: show(app, word)

# -- positions ---------------------------------------------------------------

proc offsetOf(ed: SynEdit; line, utf16: int): int =
  ## The buffer offset of an LSP position (a line past the end: the end).
  if line >= ed.getLineCount(): return ed.len
  let l = max(0, line)
  ed.lineStart(l) + byteCol(ed.getLineText(l), utf16)

proc relName(app: App; path: string): string =
  let root = projectRoot(app)
  if path.startsWith(root & "/"): path[root.len + 1 .. ^1] else: path

# -- diagnostics ---------------------------------------------------------------

proc parseDiags*(params: JsonNode): seq[Diag] =
  ## The problems of a textDocument/publishDiagnostics notification, in order.
  for d in params{"diagnostics"}.getElems:
    let r = d{"range"}
    if r == nil: continue
    var sev = d{"severity"}.getInt(1)
    if sev notin 1..4: sev = 1
    result.add Diag(line: r{"start"}{"line"}.getInt, col: r{"start"}{"character"}.getInt,
                    endLine: r{"end"}{"line"}.getInt, endCol: r{"end"}{"character"}.getInt,
                    severity: sev, message: d{"message"}.getStr.strip,
                    source: d{"source"}.getStr)
  result.sort(proc (a, b: Diag): int = cmp((a.line, a.col), (b.line, b.col)))

proc severityName(sev: int): string =
  case sev
  of 1: "error"
  of 2: "warning"
  of 3: "info"
  else: "hint"

proc severityColor(sev: int): Color =
  case sev
  of 1: color(224, 72, 72)
  of 2: color(222, 160, 40)
  else: color(90, 140, 220)

proc diagText(d: Diag): string =
  severityName(d.severity) & ": " & d.message.splitLines()[0] &
    (if d.source.len > 0: "  [" & d.source & "]" else: "")

proc handleNotification(app: var App; m: JsonNode) =
  case m{"method"}.getStr
  of "textDocument/publishDiagnostics":
    let uri = m{"params"}{"uri"}.getStr
    if uri.len == 0: return
    diags[uri] = parseDiags(m{"params"})
    inc diagSerial
  of "window/showMessage":
    if m{"params"}{"type"}.getInt(4) <= 2:     # errors and warnings only
      app.msg = "lsp: " & m{"params"}{"message"}.getStr.splitLines()[0]
  else: discard

proc showDiagnostics(app: var App) =
  ## Mark the problem lines in the gutter (next to the line numbers), and say
  ## what the problem is when the caret comes onto one.
  let uri = docUri(app)
  let here = (uri, diagSerial, cast[pointer](addr app.ed))
  if decorated != here:
    decorated = here
    app.ed.clearLineDecorations()
    var worst: Table[int, int]
    for d in diags.getOrDefault(uri):
      worst[d.line] = min(worst.getOrDefault(d.line, 9), d.severity)
    for line, sev in worst: app.ed.setLineDecoration(line, severityColor(sev))
    app.redraw = true
  let line = app.ed.currentLine.int
  if caretSeen == (uri, line, diagSerial): return
  caretSeen = (uri, line, diagSerial)
  var best = -1
  let list = diags.getOrDefault(uri)
  for i, d in list:
    if d.line == line and (best < 0 or d.severity < list[best].severity): best = i
  if best >= 0: app.msg = diagText(list[best])

proc syncTick(app: var App) =
  ## Once typing pauses, send the buffer so the server re-checks it (and a
  ## freshly opened file at once): diagnostics follow the text.
  if app.docLang.len == 0 or not gLspServers.hasKey(app.docLang.toLowerAscii): return
  let uri = docUri(app)
  if synced.getOrDefault(uri, -1) == editSerial: return
  if syncDue > 0 and epochTime() - syncDue < gLspSyncDelay: return
  let c = clientFor(app, app.docLang, explicit = false)
  if c == nil or not c.initialized: return
  c.syncDoc(uri, app.docLang, app.ed.fullText())
  synced[uri] = editSerial

proc syncNow(app: var App; c: LspClient) =
  let uri = docUri(app)
  if synced.getOrDefault(uri, -1) != editSerial:
    c.syncDoc(uri, app.docLang, app.ed.fullText())
    synced[uri] = editSerial

proc gotoDiag(app: var App; forward: bool) =
  ## The next (or previous) problem in this file, wrapping around.
  let list = diags.getOrDefault(docUri(app))
  if list.len == 0: app.msg = "lsp: no problems in this file"; return
  let here = (app.ed.currentLine.int, utf16Col(app.ed.getLineText(app.ed.currentLine.int),
                                                app.cursorByte))
  var pick = -1
  if forward:
    for i, d in list:
      if (d.line, d.col) > here: (pick = i; break)
    if pick < 0: pick = 0
  else:
    for i in countdown(list.high, 0):
      if (list[i].line, list[i].col) < here: (pick = i; break)
    if pick < 0: pick = list.high
  let d = list[pick]
  app.ed.gotoPos(offsetOf(app.ed, d.line, d.col))
  caretSeen = (docUri(app), d.line, diagSerial)
  app.msg = $(pick + 1) & "/" & $list.len & " " & diagText(d)

proc lspNextDiagnostic(app: var App) =
  ## Go to the next problem the language server reported in this file.
  gotoDiag(app, forward = true)

proc lspPrevDiagnostic(app: var App) =
  ## Go to the previous problem the language server reported in this file.
  gotoDiag(app, forward = false)

proc lspDiagnostics(app: var App) =
  ## List the problems the language servers reported, this file first; each
  ## line links to its place.
  let cur = docUri(app)
  var uris: seq[string]
  for u, list in diags:
    if list.len > 0 and u != cur: uris.add u
  uris.sort()
  if diags.getOrDefault(cur).len > 0: uris.insert(cur, 0)
  if uris.len == 0: app.msg = "lsp: no problems reported"; return
  var t = "#+title: Problems\n"
  for u in uris:
    let path = pathOfUri(u)
    t.add "\n* " & relName(app, path) & "\n"
    for d in diags[u]:
      t.add "- [[file:" & path & "::" & $(d.line + 1) & "][" & $(d.line + 1) & "]] " &
            diagText(d) & "\n"
  showInfoBuffer(app, "problems", t)

# -- requests ----------------------------------------------------------------

proc ask(app: var App; kind: ReqKind; meth: string; params: JsonNode): bool =
  ## Send a request for the buffer at the caret; the reply comes on a tick.
  if app.docLang.len == 0:
    app.msg = "lsp: no language server for this buffer"; return false
  let c = clientFor(app, app.docLang, explicit = true)
  if c == nil:
    if not gLspServers.hasKey(app.docLang.toLowerAscii):
      app.msg = "no language server registered for " & app.docLang
    return false
  if not c.initialized:
    app.msg = "lsp: the " & app.docLang & " language server is starting -- try again in a moment"
    return false
  syncNow(app, c)
  let id = c.sendRequest(meth, params)
  let line = app.ed.currentLine.int
  pending[(app.docLang.toLowerAscii, id)] = Pending(kind: kind, uri: docUri(app),
    word: wordBeforeCursor(app), serial: editSerial, line: line,
    col: app.cursorByte, at: epochTime())
  true

proc locations*(reply: JsonNode): seq[tuple[path: string; line, col: int]] =
  ## A definition / references reply: a Location, a list of them, or of
  ## LocationLinks (which point at the name inside the target).
  let r = if reply != nil: reply{"result"} else: nil
  if r == nil or r.kind == JNull: return
  let list = if r.kind == JArray: r.getElems else: @[r]
  for x in list:
    let uri = if x{"targetUri"} != nil: x{"targetUri"}.getStr else: x{"uri"}.getStr
    let rng = if x{"targetSelectionRange"} != nil: x{"targetSelectionRange"}
              elif x{"targetRange"} != nil: x{"targetRange"}
              else: x{"range"}
    if uri.len == 0 or rng == nil: continue
    result.add (pathOfUri(uri), rng{"start"}{"line"}.getInt, rng{"start"}{"character"}.getInt)

proc hoverText*(reply: JsonNode): string =
  ## A hover reply as plain text: MarkupContent, a MarkedString or a list of
  ## them; Markdown code fences dropped.
  let r = if reply != nil: reply{"result"} else: nil
  if r == nil or r.kind == JNull: return
  proc part(x: JsonNode): string =
    if x.kind == JString: x.getStr
    elif x.kind == JObject: x{"value"}.getStr
    else: ""
  let c = r{"contents"}
  if c == nil: return
  var parts: seq[string]
  if c.kind == JArray:
    for x in c: parts.add part(x)
  else: parts.add part(c)
  var lines: seq[string]
  for p in parts:
    for l in p.splitLines:
      if l.strip.startsWith("```"): continue
      lines.add l
    lines.add ""
  lines.join("\n").strip

proc jumpTo(app: var App; path: string; line, col: int) =
  ## Go to an LSP position in `path`, remembering where we were for M-,.
  jumps.add (app.filePath, app.ed.cursor.int)
  if path != app.filePath: openFile(app, path)
  if app.filePath != path:
    app.msg = "lsp: cannot open " & path; return
  app.ed.gotoPos(offsetOf(app.ed, line, col))

proc applyEdits(app: var App; reply: JsonNode): int =
  ## Apply a formatting reply's TextEdits, last first so earlier offsets hold.
  ## Returns how many there were.
  let r = if reply != nil: reply{"result"} else: nil
  if r == nil or r.kind != JArray: return 0
  var edits: seq[tuple[a, b: int; text: string]]
  for e in r:
    let rng = e{"range"}
    if rng == nil: continue
    let a = offsetOf(app.ed, rng{"start"}{"line"}.getInt, rng{"start"}{"character"}.getInt)
    let b = offsetOf(app.ed, rng{"end"}{"line"}.getInt, rng{"end"}{"character"}.getInt)
    edits.add (a, max(a, b), e{"newText"}.getStr)
  edits.sort(proc (x, y: tuple[a, b: int; text: string]): int = cmp(y.a, x.a))
  let line = app.ed.currentLine.int
  for e in edits:
    if e.b > e.a:
      app.ed.replaceRange(e.a, e.b - 1, e.text)
    elif e.text.len > 0:
      app.ed.setSelection(0, -1)
      app.ed.gotoPos(e.a)
      app.ed.insertText(e.text)
  if edits.len > 0:
    app.ed.markChanged()
    app.ed.gotoPos(app.ed.lineStart(min(line, app.ed.getLineCount() - 1)))
    lspEdited(app)
  edits.len

proc handleReply(app: var App; p: Pending; m: JsonNode) =
  if m{"error"} != nil and m{"error"}.kind == JObject:
    app.msg = "lsp: " & m{"error"}{"message"}.getStr("request failed"); return
  if p.uri != docUri(app):
    return                                      # the user moved on to another file
  case p.kind
  of rkDefinition:
    let locs = locations(m)
    if locs.len == 0: app.msg = "lsp: no definition found"; return
    let l = locs[0]
    jumpTo(app, l.path, l.line, l.col)
    app.msg = "definition: " & relName(app, l.path) & ":" & $(l.line + 1) &
              (if locs.len > 1: "  (" & $locs.len & " found; S-F12 lists uses)" else: "")
  of rkReferences:
    let locs = locations(m)
    if locs.len == 0: app.msg = "lsp: no references found"; return
    var files: Table[string, seq[string]]
    var t = "#+title: References" & (if p.word.len > 0: ": " & p.word else: "") & "\n\n"
    for l in locs:
      if not files.hasKey(l.path):
        files[l.path] = (try: readFile(l.path).splitLines() except CatchableError: @[])
      let src = files[l.path]
      let text = if l.line < src.len: src[l.line].strip else: ""
      t.add "- [[file:" & l.path & "::" & $(l.line + 1) & "][" & relName(app, l.path) &
            ":" & $(l.line + 1) & "]]  " & text & "\n"
    showInfoBuffer(app, "references", t)
    app.msg = $locs.len & " references"
  of rkHover:
    let text = hoverText(m)
    if text.len == 0: app.msg = "lsp: nothing known here"; return
    lastHover = (p.uri, p.line, p.col, epochTime(), text)
    let first = text.splitLines()[0]
    app.msg = first & (if text.splitLines().len > 1: "   (C-c h again: all of it)" else: "")
  of rkFormat:
    if p.serial != editSerial:
      app.msg = "lsp: the buffer changed while formatting -- format again"; return
    let n = applyEdits(app, m)
    app.msg = if n == 0: "lsp: already formatted" else: "formatted (" & $n & " edits; C-z undoes)"

proc lspDefinition(app: var App) =
  ## Go to the definition of the name at the caret (M-, comes back).
  if ask(app, rkDefinition, "textDocument/definition", posParams(app)):
    app.msg = "lsp: looking up the definition..."

proc lspBack(app: var App) =
  ## Back to where the last go-to-definition left from.
  if jumps.len == 0: app.msg = "lsp: nowhere to go back to"; return
  let j = jumps.pop()
  if j.path.len > 0 and j.path != app.filePath: openFile(app, j.path)
  app.ed.gotoPos(j.pos)

proc lspReferences(app: var App) =
  ## List every use of the name at the caret, each linked to its place.
  var params = posParams(app)
  params["context"] = %*{"includeDeclaration": true}
  if ask(app, rkReferences, "textDocument/references", params):
    app.msg = "lsp: finding references..."

proc lspHover(app: var App) =
  ## What the language server knows about the name at the caret (its
  ## signature, its documentation) in the status bar; again: all of it.
  let line = app.ed.currentLine.int
  if lastHover.text.len > 0 and lastHover.uri == docUri(app) and lastHover.line == line and
     lastHover.col == app.cursorByte and epochTime() - lastHover.at < 30:
    showInfoBuffer(app, "hover", lastHover.text)
    lastHover.text = ""
    return
  discard ask(app, rkHover, "textDocument/hover", posParams(app))

proc lspFormat(app: var App) =
  ## Reformat the buffer with the language server's formatter (R: styler).
  let ts = if app.docLang.toLowerAscii in ["python"]: 4 else: 2
  if ask(app, rkFormat, "textDocument/formatting",
         %*{"textDocument": {"uri": docUri(app)},
            "options": {"tabSize": ts, "insertSpaces": true}}):
    app.msg = "lsp: formatting..."

proc lspTick*(app: var App) =
  ## Every editor tick: take replies (shown only if still current), notice a
  ## server that died while starting, and send a request once typing paused.
  var got: seq[(string, JsonNode)]          # taken first: handlers may start servers
  for lang, c in clients:
    for m in c.poll(): got.add (lang, m)
  for (lang, m) in got:
    let id = if m{"id"} != nil and m{"id"}.kind == JInt: m{"id"}.getInt else: -1
    if id >= 0 and inFlight == id and lang == inFlightLang:
      inFlight = -1
      if asked == (editSerial, app.ed.currentLine.int):
        items = labelsOf(m)
        let word = wordBeforeCursor(app)
        if word.len >= 2: show(app, word)
    elif id >= 0 and pending.hasKey((lang, id)):
      let p = pending[(lang, id)]
      pending.del((lang, id))
      handleReply(app, p, m)
    elif id < 0:
      handleNotification(app, m)
  var stale: seq[(string, int)]
  for k, p in pending:
    if epochTime() - p.at > 15: stale.add k
  for k in stale:
    pending.del k
    app.msg = "lsp: no answer from the " & k[0] & " language server"
  syncTick(app)
  showDiagnostics(app)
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
  synced[docUri(app)] = editSerial
  inFlight = c.sendRequest("textDocument/completion", posParams(app))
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
  synced[docUri(app)] = editSerial
  let line = app.ed.currentLine.int
  items = c.completion(docUri(app), line,
                       utf16Col(app.ed.getLineText(line), app.cursorByte))
  let word = wordBeforeCursor(app)
  show(app, word)
  if not app.completionActive: app.msg = "no completions"

proc extend*(app: var App) =
  defaultServers()
  defcommand("complete", "LSP: complete at cursor", lspComplete)
  bindkey("C-Space", "complete")
  defcommand("lsp-definition", "LSP: go to the definition of the name at the caret", lspDefinition)
  defcommand("lsp-back", "LSP: back to where go-to-definition left from", lspBack)
  defcommand("lsp-references", "LSP: list the uses of the name at the caret", lspReferences)
  defcommand("lsp-hover", "LSP: what the server knows about the name at the caret", lspHover)
  defcommand("lsp-format", "LSP: reformat the buffer with the server's formatter", lspFormat)
  defcommand("lsp-diagnostics", "LSP: list the problems the servers reported", lspDiagnostics)
  defcommand("lsp-next-diagnostic", "LSP: go to the next problem in this file", lspNextDiagnostic)
  defcommand("lsp-prev-diagnostic", "LSP: go to the previous problem in this file", lspPrevDiagnostic)
  bindkey("M-.", "lsp-definition")
  bindkey("F12", "lsp-definition")
  bindkey("M-,", "lsp-back")
  bindkey("S-F12", "lsp-references")
  bindkey("C-c h", "lsp-hover")
  bindkey("C-c =", "lsp-format")
  bindkey("M-n", "lsp-next-diagnostic")
  bindkey("M-p", "lsp-prev-diagnostic")
  addHook("after-edit", proc(a: var App) = lspEdited(a))
  addHook("tick", proc(a: var App) = lspTick(a))
