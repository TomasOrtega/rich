import Rich.Pager
import Rich.Prompt

open Rich

private def check [BEq α] [Repr α] (name : String) (actual expected : α) : IO Unit := do
  unless actual == expected do
    throw (IO.userError s!"{name}: expected {reprStr expected}, got {reprStr actual}")

private def expectError (message : String) (action : IO α) : IO Unit := do
  let error ← try
    discard action
    pure none
  catch e => pure (some e.toString)
  match error with
  | some e => unless (e.splitOn message).length > 1 do
      throw (IO.userError s!"expected error containing {message}, got {e}")
  | none => throw (IO.userError s!"expected error containing {message}")

private def waitFlag (flag : IO.Ref Bool) : IO Unit := do
  let deadline := (← IO.monoMsNow) + 5000
  while !(← flag.get) do
    if (← IO.monoMsNow) >= deadline then throw (IO.userError "worker timed out")
    IO.sleep 1

private def joinWorker (task : _root_.Task (Except IO.Error Unit)) : IO Unit := do
  match ← IO.wait task with
  | .ok _ => pure ()
  | .error e => throw e

/-- Create another thread before entering a buffer context; the returned action runs it
and waits for it. Barriers make the interleaving deterministic, and waits are bounded. -/
private def worker (action : IO Unit) : IO (IO Unit) := do
  let go ← IO.mkRef false
  let done ← IO.mkRef false
  let task ← IO.asTask (prio := .dedicated) do
    try
      waitFlag go
      action
    finally done.set true
  return do
    go.set true
    waitFlag done
    joinWorker task

private def checkIdle (c : Console) : IO Unit := do
  check "buffer contexts cleaned up" (← c.state.get).threadBuffers.isEmpty true

private def captureThreads : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false) (record := true)
  let runWorker ← worker (c.print "worker")
  let captured ← c.capture do
    c.print "captured"
    runWorker
  check "capture stays on its thread" captured "captured\n"
  check "worker output" (← Console.getBufferOutput output) "worker\n"
  check "worker recording" (← c.exportText) "worker\n"
  checkIdle c

private def concurrentCaptures : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false)
  let other ← IO.mkRef ""
  let runWorker ← worker do other.set (← c.capture (c.print "worker capture"))
  let captured ← c.capture do
    c.print "main capture"
    runWorker
  check "main capture" captured "main capture\n"
  check "other capture" (← other.get) "worker capture\n"
  check "both captures suppress output" (← Console.getBufferOutput output) ""
  checkIdle c

private def bufferedThreads : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false)
  let runWorker ← worker (c.print "worker")
  c.withBuffer do
    c.print "buffered"
    runWorker
    check "worker flushes independently" (← Console.getBufferOutput output) "worker\n"
  check "buffer flush order" (← Console.getBufferOutput output) "worker\nbuffered\n"
  checkIdle c

private def nestedCapture : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false)
  let inner ← IO.mkRef ""
  let outer ← c.capture do
    c.print "before"
    inner.set (← c.capture (c.print "inner"))
    c.print "after"
  -- Like Python rich, captures on the same thread share that thread's buffer.
  check "inner capture" (← inner.get) "before\ninner\n"
  check "outer capture" outer "after\n"
  check "nested captures suppress output" (← Console.getBufferOutput output) ""
  checkIdle c

private def failedCapture : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false)
  let ready ← IO.mkRef false
  let release ← IO.mkRef false
  let done ← IO.mkRef false
  let task ← IO.asTask (prio := .dedicated) do
    try
      c.withBuffer do
        c.print "pending worker"
        ready.set true
        waitFlag release
    finally done.set true
  waitFlag ready
  expectError "capture failed" (c.capture do
    c.print "discard"
    throw (IO.userError "capture failed"))
  c.print "after"
  release.set true
  waitFlag done
  joinWorker task
  check "failure preserves another thread's buffer" (← Console.getBufferOutput output)
    "after\npending worker\n"
  checkIdle c

private def pagerThreads : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false)
  let page ← IO.mkRef ""
  let runWorker ← worker (c.print "worker")
  c.withPagerUsing (do c.print "page"; runWorker) (pager := ⟨page.set⟩)
  check "pager captures its thread" (← page.get) "page\n"
  check "pager leaves worker output" (← Console.getBufferOutput output) "worker\n"
  checkIdle c
  expectError "pager failed" (c.withPagerUsing (c.print "failed page")
    (pager := ⟨fun _ => throw (IO.userError "pager failed")⟩))
  checkIdle c
  c.print "after"
  check "pager failure leaves console usable" (← Console.getBufferOutput output) "worker\nafter\n"

private def failedPagerBodies : IO Unit := do
  let (c, output) ← Console.newBuffer (forceTerminal := false)
  let displayed ← IO.mkRef false
  let runWorker ← worker (c.print "worker")
  expectError "pager body failed" (c.withPagerUsing (do
    c.print "page"
    runWorker
    throw (IO.userError "pager body failed") : IO Unit)
    (pager := ⟨fun _ => displayed.set true⟩))
  check "failed pager body skips pager" (← displayed.get) false
  check "failed pager body flushes its thread" (← Console.getBufferOutput output) "worker\npage\n"
  checkIdle c
  -- The core pager's documented failure path discards the captured body.
  let runWorker ← worker (c.print "second worker")
  expectError "core pager failed" (c.withPager do
    c.print "discard"
    runWorker
    throw (IO.userError "core pager failed"))
  check "core pager failure leaves worker output" (← Console.getBufferOutput output)
    "worker\npage\nsecond worker\n"
  checkIdle c

private def inputEof : IO Unit := do
  let (c, _) ← Console.newBuffer (forceTerminal := false)
  expectError "EOFError" (IO.withStdin (← streamOfString "") c.input)
  check "blank input is not EOF" (← IO.withStdin (← streamOfString "\n") c.input) ""
  check "input removes line ending" (← IO.withStdin (← streamOfString "value\r\n") c.input) "value"
  expectError "EOFError" (IO.withStdin (← streamOfString "")
    (IntPrompt.ask "Number" (console := some c)))
  let attempts ← IO.mkRef 0
  let kind := { IntPrompt.kind with prePrompt := do
    let n ← attempts.modifyGet fun n => (n + 1, n + 1)
    if n > 1 then throw (IO.userError "unexpected retry after EOF") }
  let p ← PromptBase.new kind "PIN" (console := some c) (password := true)
  expectError "EOFError" (IO.withStdin (← streamOfString "") p.call)
  check "password EOF prompts once" (← attempts.get) 1
  check "password blank line selects default"
    (← IO.withStdin (← streamOfString "\n")
      (IntPrompt.ask "PIN" (console := some c) (password := true) (default := some 7))) 7
  check "explicit stream keeps default behavior"
    (← IntPrompt.ask "Number" (console := some c) (stream := some (← streamOfString ""))
      (default := some 9)) 9

def main : IO Unit := do
  captureThreads
  concurrentCaptures
  bufferedThreads
  nestedCapture
  failedCapture
  pagerThreads
  failedPagerBodies
  inputEof
  IO.println "Console regression tests passed."
