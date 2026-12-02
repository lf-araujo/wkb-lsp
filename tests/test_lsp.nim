## test_lsp -- completion as you type, without waiting on the server: the word
## at the cursor, filtering, reply parsing, the R command, and (when R's
## languageserver is installed) a real round trip where typing never blocks.
##   built by the editor's tester (it puts the package on the path)
import std/[json, times, os, strutils]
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
echo "lsp ok"
