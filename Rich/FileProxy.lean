import Rich.Console
import Rich.Ansi

/-!
# FileProxy

A stream that sends complete lines written to it to a console, so ordinary output (e.g.
`IO.println`) appears above a live display instead of corrupting it (rich `file_proxy.py`).
ANSI styles in the written text are decoded into rich styles (rich `AnsiDecoder.decode_line`).

```lean
let proxy ← FileProxy.new console (← IO.getStdout)
let old ← IO.setStdout proxy.toStream
IO.println "\x1b[1mbold\x1b[0m goes through the console"
let _ ← IO.setStdout old
```

## Differences from Python

* Python replaces `sys.stdout` globally. Lean's `IO.setStdout`/`IO.setStderr` replace the
  streams of the *current thread* only, so output written from other threads (tasks) is not
  redirected.
* The stream's byte-level `write` decodes UTF-8 (keeping incomplete sequences until the next
  write); `putStr` (used by `IO.print`/`IO.println`) passes strings through directly.
* rich's `write` returns 0 (a quirk of its loop); `write` here returns the number of characters
  written.
-/

namespace Rich
namespace FileProxy

/-- Decode one line of ANSI-styled text, carrying the style across lines (rich `AnsiDecoder.decode_line`). -/
def decodeAnsiLine (style : Style) (line : String) : Text × Style :=
  let (t, d) := (AnsiDecoder.mk style).decodeLine line
  (t, d.style)

end FileProxy

/-- Sends lines written to it to a console (rich `FileProxy`). -/
structure FileProxy where
  console : Console
  /-- The stream being proxied (rich `rich_proxied_file`). -/
  file : IO.FS.Stream
  buffer : IO.Ref (Array String)
  decoderStyle : IO.Ref Style
  pendingBytes : IO.Ref ByteArray

namespace FileProxy

def new (console : Console) (file : IO.FS.Stream) : IO FileProxy := do
  return { console, file, buffer := ← IO.mkRef #[], decoderStyle := ← IO.mkRef Style.null,
           pendingBytes := ← IO.mkRef .empty }

/-- The proxied stream (rich `rich_proxied_file`). -/
def richProxiedFile (fp : FileProxy) : IO.FS.Stream := fp.file

/-- Write text: complete lines are decoded and printed to the console, a trailing partial
line is buffered (rich `FileProxy.write`). -/
def write (fp : FileProxy) (text : String) : IO Nat := do
  if text.isEmpty then return 0
  let parts := (text.splitOn "\n").toArray
  let mut lines : Array String := #[]
  if parts.size == 1 then
    fp.buffer.modify (·.push text)
  else
    let buffered := String.join (← fp.buffer.get).toList
    fp.buffer.set #[]
    lines := lines.push (buffered ++ parts[0]!)
    for i in [1:parts.size - 1] do lines := lines.push parts[i]!
    let last := parts[parts.size - 1]!
    if !last.isEmpty then fp.buffer.modify (·.push last)
  if !lines.isEmpty then
    fp.console.withBuffer do
      let mut decoded : Array Text := #[]
      for line in lines do
        let (t, st) := decodeAnsiLine (← fp.decoderStyle.get) line
        fp.decoderStyle.set st
        decoded := decoded.push t
      fp.console.print ((Text.new "\n").join decoded)
  return text.length

/-- Print any buffered partial line (rich `FileProxy.flush`). -/
def flush (fp : FileProxy) : IO Unit := do
  let output := String.join (← fp.buffer.get).toList
  if !output.isEmpty then fp.console.print output
  fp.buffer.set #[]

/-- Decode as much of the pending bytes as is valid UTF-8. -/
private def writeBytes (fp : FileProxy) (bytes : ByteArray) : IO Unit := do
  let data := (← fp.pendingBytes.get) ++ bytes
  match String.fromUTF8? data with
  | some s => fp.pendingBytes.set .empty; let _ ← fp.write s
  | none =>
    -- keep an incomplete trailing sequence (at most 3 bytes) for the next write
    let mut cut := data.size
    let mut found := false
    for k in [1:4] do
      if !found && k ≤ data.size then
        if let some s := String.fromUTF8? (data.extract 0 (data.size - k)) then
          let _ ← fp.write s
          cut := data.size - k
          found := true
    if found then fp.pendingBytes.set (data.extract cut data.size)
    else
      fp.pendingBytes.set .empty
      let s := String.ofList (data.toList.map fun b => if b < 128 then Char.ofNat b.toNat else '�')
      let _ ← fp.write s

/-- The proxy as a Lean stream, e.g. for `IO.setStdout`. Reads, `getLine` and `isTty` go to the
proxied stream. -/
def toStream (fp : FileProxy) : IO.FS.Stream where
  flush := fp.flush
  read := fp.file.read
  write := fp.writeBytes
  getLine := fp.file.getLine
  putStr := fun s => do let _ ← fp.write s
  isTty := fp.file.isTty

end FileProxy
end Rich
