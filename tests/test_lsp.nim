## test_lsp -- completion as you type, without waiting on the server: the word
## at the cursor, filtering, reply parsing, the R command, and (when R's
## languageserver is installed) a real round trip where typing never blocks.
##   built by the editor's tester (it puts the package on the path)
import std/[json, times, os, strutils, sequtils, tables]
include "../lsp.nim"

block word_and_filtering:
  var app = App()
  app.ed.setText("x <- me\n")
  app.ed.gotoLine(1, 7)
  doAssert wordBeforeCursor(app) == "me"
  doAssert matching(@["mean", "median", "me", "Mean.Date", "sum"], "me") ==
    @["mean", "median", "Mean.Date"], "case-insensitive, not the word itself"

block reply_shapes:
  doAssert labelsOf(%*{"id": 1, "result": [{"label": "a"}, {"label": "b"}]}) == @["a", "b"]
  doAssert labelsOf(%*{"id": 1, "result": {"isIncomplete": false, "items": [{"label": "c"}]}}) == @["c"]
  doAssert labelsOf(%*{"id": 1, "result": nil}).len == 0
  doAssert labelsOf(nil).len == 0

block r_command_is_quoted_for_the_shell:
  defaultServers()
  when not defined(windows):
    doAssert "'languageserver::run()'" in gLspServers["r"], gLspServers["r"]

block missing_server_is_not_retried_per_keystroke:
  gLspServers["nosuchlang"] = "wkb-no-such-language-server --stdio"
  var app = App()
  app.docLang = "nosuchlang"
  app.ed.setText("abc\n"); app.ed.gotoLine(1, 3)
  discard clientFor(app, "nosuchlang", explicit = false)
  # the first attempt either fails at once or the shell starts and exits:
  for i in 0 ..< 20: (discard clientFor(app, "nosuchlang", false); os.sleep(20))
  doAssert "nosuchlang" in failedAt, "a failed start is remembered"
  let t0 = epochTime()
  for i in 0 ..< 200: discard clientFor(app, "nosuchlang", explicit = false)
  doAssert epochTime() - t0 < 0.2, "and not re-spawned on every keystroke"
  doAssert "install it" in app.msg, app.msg

block r_round_trip:
  if findExe("R").len == 0 or execShellCmd("Rscript -e 'quit(status = !requireNamespace(\"languageserver\", quietly = TRUE))' >/dev/null 2>&1") != 0:
    echo "test_lsp: R or languageserver missing -- round trip skipped"
  else:
    let dir = getTempDir() / "wkb_test_lsp"
    createDir(dir)
    var app = App()
    app.filePath = dir / "a.R"
    app.docLang = "r"
    app.ed.setText("x <- me\n")
    app.ed.gotoLine(1, 7)
    var worst = 0.0
    let t0 = epochTime()
    lspEdited(app)                           # a keystroke: must not wait
    while not app.completionActive and epochTime() - t0 < 60:
      let t = epochTime()
      lspTick(app)                           # a tick: must not wait either
      worst = max(worst, epochTime() - t)
      os.sleep(30)
    doAssert app.completionActive, "R's server answered: " & app.msg
    doAssert "mean" in app.completionItems, $app.completionItems
    echo "R round trip ok: popup after ", formatFloat(epochTime() - t0, ffDecimal, 1),
         " s; slowest tick ", formatFloat(worst * 1000, ffDecimal, 1), " ms"
    doAssert worst < 0.25, "a tick waited on the server"
    for c in clients.values: c.stop()
block uris_and_columns:
  doAssert uriOf("/home/me/One Drive - X/a#1.R") == "file:///home/me/One%20Drive%20-%20X/a%231.R"
  doAssert pathOfUri(uriOf("/home/me/One Drive - X/a#1.R")) == "/home/me/One Drive - X/a#1.R"
  doAssert pathOfUri("file:///tmp/%C3%A9t%C3%A9.R") == "/tmp/été.R"
  let line = "é <- \xF0\x9F\x98\x80 + x"   # é: 2 bytes/1 unit; emoji: 4 bytes/2 units
  doAssert utf16Col(line, 2) == 1
  doAssert utf16Col(line, line.find('+')) == 8
  doAssert byteCol(line, 8) == line.find('+')
  doAssert byteCol(line, 999) == line.len

block reply_parsing:
  let ds = parseDiags(%*{"uri": "file:///a.R", "diagnostics": [
    {"range": {"start": {"line": 3, "character": 1}, "end": {"line": 3, "character": 4}},
     "severity": 2, "message": "w", "source": "lintr"},
    {"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 1}},
     "message": "e"}]})
  doAssert ds.len == 2 and ds[0].line == 0 and ds[0].severity == 1, "sorted; no severity = error"
  doAssert ds[1].source == "lintr" and ds[1].severity == 2
  let loc = %*{"uri": "file:///x%20y.nim", "range": {"start": {"line": 4, "character": 2},
                                                      "end": {"line": 4, "character": 5}}}
  doAssert locations(%*{"result": loc}) == @[("/x y.nim", 4, 2)]
  doAssert locations(%*{"result": [loc, loc]}).len == 2
  doAssert locations(%*{"result": [{"targetUri": "file:///t.nim",
    "targetRange": {"start": {"line": 1, "character": 0}, "end": {"line": 9, "character": 0}},
    "targetSelectionRange": {"start": {"line": 2, "character": 5}, "end": {"line": 2, "character": 8}}}]}) ==
    @[("/t.nim", 2, 5)], "a LocationLink points at the name"
  doAssert locations(%*{"result": nil}).len == 0
  doAssert hoverText(%*{"result": {"contents": {"kind": "markdown",
    "value": "```r\nmean(x, ...)\n```\nArithmetic Mean"}}}) == "mean(x, ...)\nArithmetic Mean"
  doAssert hoverText(%*{"result": {"contents": ["a", {"language": "nim", "value": "b"}]}}) == "a\n\nb"
  doAssert hoverText(%*{"result": nil}) == ""

block r_features:
  if findExe("R").len == 0 or execShellCmd("Rscript -e 'quit(status = !requireNamespace(\"languageserver\", quietly = TRUE))' >/dev/null 2>&1") != 0:
    echo "test_lsp: R or languageserver missing -- feature round trip skipped"
  else:
    let dir = getTempDir() / "wkb test lsp é"          # a space and an accent in the path
    createDir(dir)
    writeFile(dir / "f.R", "")
    clients.clear(); failedAt.clear()          # the round trip above stopped its server
    var app = App()
    app.filePath = dir / "f.R"
    app.docLang = "r"
    app.ed.setText("sq <- function(v) v^2\ny <- sq(3)\nz<-c(1,2 ,3)\nw <- (\n")
    proc waitFor(cond: proc (): bool; what: string) =
      let t0 = epochTime()
      while not cond() and epochTime() - t0 < 60:
        lspTick(app); os.sleep(30)
      doAssert cond(), what & ": " & app.msg
    lspEdited(app)
    waitFor(proc (): bool = diags.getOrDefault(docUri(app)).len > 0, "diagnostics arrive")
    let ds = diags[docUri(app)]
    doAssert ds.anyIt(it.line == 3), "the unclosed paren is a problem: " & $ds
    lspTick(app)
    app.ed.gotoLine(1, 0)
    lspNextDiagnostic(app)
    doAssert "/" in app.msg and app.ed.currentLine.int == ds[0].line, app.msg
    # hover and definition on `sq` in line 2
    app.ed.setText("sq <- function(v) v^2\ny <- sq(3)\n"); lspEdited(app)
    app.ed.gotoLine(2, 6)
    app.msg = ""
    var tries = 0                               # the server parses after a change:
    while lastHover.text.len == 0 and tries < 150:   # ask again, as a user would
      if pending.len == 0: lspHover(app)
      lspTick(app); os.sleep(100); inc tries
    doAssert lastHover.text.len > 0, "hover answers: " & app.msg
    doAssert "function" in lastHover.text or "sq" in lastHover.text, lastHover.text
    lspDefinition(app)
    waitFor(proc (): bool = app.ed.currentLine.int == 0, "definition jumps to line 1")
    lspBack(app)
    doAssert app.ed.currentLine.int == 1, "M-, comes back"
    # formatting (styler): z<-c(1,2 ,3) -> z <- c(1, 2, 3)
    if execShellCmd("Rscript -e 'quit(status = !requireNamespace(\"styler\", quietly = TRUE))' >/dev/null 2>&1") == 0:
      app.ed.setText("z<-c(1,2 ,3)\n"); lspEdited(app)
      lspTick(app)
      lspFormat(app)
      waitFor(proc (): bool = app.ed.getLineText(0) == "z <- c(1, 2, 3)", "styler formats")
      echo "R features ok: diagnostics, next problem, hover, definition, back, format"
    for c in clients.values: c.stop()
echo "lsp ok"
