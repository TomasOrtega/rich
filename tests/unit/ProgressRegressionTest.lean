import Rich.Progress

/-!
Behavioral regressions for file readers, live-display reuse and tracked progress. These
assert correct state transitions, independently of Python Rich's golden output.

Run with a timeout so a live-display recursion regression cannot hang the test suite:
`timeout 20s lake env lean --run tests/unit/ProgressRegressionTest.lean`.
Pass `reader`, `live` or `track` to run one group.
-/

open Rich

private def check (condition : Bool) (message : String) : IO Unit := do
  unless condition do throw (IO.userError message)

private def quietConsole : IO Console := do
  let (console, _) ← Console.newBuffer (forceTerminal := false) (highlight := false)
  return console

private def newProgress (autoRefresh := false) : IO Progress := do
  Progress.new (console := some (← quietConsole)) (autoRefresh := autoRefresh)
    (transient := true) (redirectStdout := false) (redirectStderr := false)

private def checkCompleted (p : Progress) (id : TaskID) (expected : PyNum) (label : String) : IO Unit := do
  let actual := (← p.getTask id).completed
  check (actual == expected) s!"{label}: expected completed={expected}, got {actual}"

private def readerOf (data : ByteArray) : IO Reader := do
  let p ← newProgress
  let stream := IO.FS.Stream.ofBuffer (← IO.mkRef { data })
  p.wrapFile stream (total := some data.size)

private def expectDecodeError (action : IO α) (label : String) : IO Unit := do
  let error ← try
    let _ ← action
    pure none
  catch e => pure (some e)
  match error with
  | none => throw (IO.userError s!"{label}: invalid UTF-8 was silently accepted")
  | some e => check (e.toString.startsWith "UnicodeDecodeError:") s!"{label}: wrong error: {e}"

private def testReader : IO Unit := do
  let data := ByteArray.mk #[255, 10, 65, 10]
  -- Every String-returning binary API must reject the same invalid line.
  let all ← readerOf data
  expectDecodeError all.read "read"
  checkCompleted all.progress all.task 4 "read advances consumed bytes on error"
  let one ← readerOf data
  expectDecodeError one.readLine "readLine"
  checkCompleted one.progress one.task 2 "readLine advances the invalid line"
  let lines ← readerOf data
  expectDecodeError lines.readLines "readLines"
  checkCompleted lines.progress lines.task 2 "readLines advances the invalid line"
  check ((← lines.readLine) == "A\n") "readLines consumed the following valid line on error"
  checkCompleted lines.progress lines.task 4 "readLines resumes after the invalid line"
  -- A failure after a valid prefix accounts for both consumed lines.
  let withPrefix ← readerOf (ByteArray.mk #[65, 10, 255, 10, 66, 10])
  expectDecodeError withPrefix.readLines "readLines after a valid prefix"
  checkCompleted withPrefix.progress withPrefix.task 4 "readLines accounts for its prefix on error"
  check ((← withPrefix.readLine) == "B\n") "readLines lost data following its invalid line"
  -- The byte API remains available for arbitrary binary input.
  let bytes ← readerOf data
  check ((← bytes.readLineBytes) == ByteArray.mk #[255, 10]) "readLineBytes altered binary data"
  check ((← bytes.readBytes) == ByteArray.mk #[65, 10]) "readBytes lost the remaining data"
  checkCompleted bytes.progress bytes.task 4 "byte reads account for every byte"
  let valid ← readerOf "é\nb\n".toUTF8
  check ((← valid.readLines (some 2)) == #["é\n"]) "binary readLines hint must count bytes"
  checkCompleted valid.progress valid.task 3 "valid binary readLines byte count"
  check ((← valid.readLines) == #["b\n"]) "valid binary readLines lost its remainder"
  checkCompleted valid.progress valid.task 5 "valid binary readLines final byte count"

private def testLive : IO Unit := do
  let console ← quietConsole
  let make := Live.new (some (.static (.str "working"))) (console := some console)
    (autoRefresh := false) (transient := true) (redirectStdout := false) (redirectStderr := false)
  let outer ← make
  let reused ← make
  outer.start
  reused.start
  check (← reused.nestedRef.get) "the first activation should be nested"
  reused.stop
  outer.stop
  check (← Live.liveStack console).isEmpty "nested activation did not clear the live stack"
  reused.start
  try
    -- Check before refresh: old code fails promptly here instead of recursing forever.
    check (!(← reused.nestedRef.get)) "a restarted root retains its previous nested flag"
    reused.refresh
    check ((← Live.liveStack console).size == 1) "restarted root was registered more than once"
  finally reused.stop
  check (← Live.liveStack console).isEmpty "restarted root leaked its live-stack entry"
  let state ← console.state.get
  check (state.liveCount == 0 && state.renderHooks.isEmpty) "restarted root leaked console state"

private def waitCompleted (p : Progress) (id : TaskID) (expected : PyNum) : IO Unit := do
  let deadline := (← IO.monoNanosNow) + 2000000000
  while (← p.getTask id).completed != expected do
    if (← IO.monoNanosNow) ≥ deadline then
      throw (IO.userError s!"timed out waiting for completed={expected}")
    IO.sleep 1

private def testTrack : IO Unit := do
  for autoRefresh in [false, true] do
    let p ← newProgress autoRefresh
    for _ in p.track [1, 2, 3] (total := some 20) (completed := 5) do
      pure ()
    let id := (← p.taskIds)[0]!
    checkCompleted p id 8 s!"new tracked task, autoRefresh={autoRefresh}"
    let id ← p.addTask "existing" (total := some 20) (completed := 7)
    for _ in p.track [1, 2, 3] (total := some 20) (completed := 7) (taskId := some id) do
      pure ()
    checkCompleted p id 10 s!"existing tracked task, autoRefresh={autoRefresh}"
  -- Exercise periodic updates as well as the final flush, including another producer's
  -- advance between them. No absolute assignment may erase either contribution.
  let p ← newProgress true
  p.withProgress fun p => do
    let id ← p.addTask "interleaved" (total := some 100) (completed := 5)
    let thread ← TrackThread.start p id 0.001
    try
      thread.completed.set 2
      waitCompleted p id 7
      p.advance id 4
      thread.completed.set 3
    finally thread.stop
    checkCompleted p id 12 "periodic updates plus final flush retain external advances"

def main (args : List String) : IO Unit := do
  for (name, test) in [("reader", testReader), ("live", testLive), ("track", testTrack)] do
    if args.isEmpty || args.contains name then
      test
      IO.println s!"{name} regressions passed"
