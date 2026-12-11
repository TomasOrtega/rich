import Rich.Console
import Rich.Regex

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

/-! ### ANSI decoding (rich `ansi.py`, line decoding only) -/

private def reAnsi : Regex.Regex :=
  Regex.compile! "(?:\\x1b[0-?])|(?:\\x1b\\](.*?)\\x1b\\\\)|(?:\\x1b([(@-Z\\\\-_]|\\[[0-?]*[ -/]*[@-~]))"

private def sgrStyleMap : Nat → Option String
  | 1 => "bold" | 2 => "dim" | 3 => "italic" | 4 => "underline" | 5 => "blink" | 6 => "blink2"
  | 7 => "reverse" | 8 => "conceal" | 9 => "strike" | 21 => "underline2"
  | 22 => "not dim not bold" | 23 => "not italic" | 24 => "not underline" | 25 => "not blink"
  | 26 => "not blink2" | 27 => "not reverse" | 28 => "not conceal" | 29 => "not strike"
  | 30 => "color(0)" | 31 => "color(1)" | 32 => "color(2)" | 33 => "color(3)" | 34 => "color(4)"
  | 35 => "color(5)" | 36 => "color(6)" | 37 => "color(7)" | 39 => "default"
  | 40 => "on color(0)" | 41 => "on color(1)" | 42 => "on color(2)" | 43 => "on color(3)"
  | 44 => "on color(4)" | 45 => "on color(5)" | 46 => "on color(6)" | 47 => "on color(7)"
  | 49 => "on default" | 51 => "frame" | 52 => "encircle" | 53 => "overline"
  | 54 => "not frame not encircle" | 55 => "not overline"
  | 90 => "color(8)" | 91 => "color(9)" | 92 => "color(10)" | 93 => "color(11)" | 94 => "color(12)"
  | 95 => "color(13)" | 96 => "color(14)" | 97 => "color(15)"
  | 100 => "on color(8)" | 101 => "on color(9)" | 102 => "on color(10)" | 103 => "on color(11)"
  | 104 => "on color(12)" | 105 => "on color(13)" | 106 => "on color(14)" | 107 => "on color(15)"
  | _ => none

/-- A token of ANSI text: plain text, an SGR parameter string, or an OSC string. -/
private inductive AnsiToken where
  | plain (s : String)
  | sgr (params : String)
  | osc (s : String)
  | other

/-- rich `_ansi_tokenize`. -/
private def tokenize (cs : Array Char) : Array AnsiToken := Id.run do
  let mut out : Array AnsiToken := #[]
  let mut position := 0
  for m in reAnsi.finditerChars cs do
    let (start, stop) := m.span
    let osc := m.groupStr cs 1
    let sgr := m.groupStr cs 2
    if start > position then out := out.push (.plain (Regex.sliceChars cs position start))
    match sgr with
    | some s =>
      if !s.isEmpty then
        if s == "(" then
          position := stop + 1
          continue
        if s.endsWith "m" then
          out := out.push (.sgr (Rich.slice s 1 (s.length - 1)))
      else
        out := out.push (match osc with | some o => .osc o | none => .other)
    | none => out := out.push (match osc with | some o => .osc o | none => .other)
    position := stop
  if position < cs.size then out := out.push (.plain (Regex.sliceChars cs position cs.size))
  return out

/-- Decode one line of text with ANSI escape codes into styled text, starting from (and
returning) the decoder's current style (rich `AnsiDecoder.decode_line`). -/
def decodeAnsiLine (style : Style) (line : String) : Text × Style := Id.run do
  let line := (line.splitOn "\r").getLast?.getD line
  let mut style := style
  let mut text := Text.new ""
  for tok in tokenize (Regex.toChars line) do
    match tok with
    | .plain s =>
      if !s.isEmpty then
        text := text.appendStr s (if style.isNull then .none else .style style)
    | .osc o =>
      if o.startsWith "8;" then
        match ((o.drop 2).toString.splitOn ";") with
        | _ :: rest@(_ :: _) =>
          let link := ";".intercalate rest
          style := style.updateLink (if link.isEmpty then none else some link)
        | _ => pure ()
    | .sgr params =>
      let codes : Array Nat := ((params.splitOn ";").filter fun c => c.isEmpty || c.all Char.isDigit).toArray.map
        fun c => if c.isEmpty then 0 else min 255 (c.toNat?.getD 0)
      let mut i := 0
      while i < codes.size do
        let code := codes[i]!
        i := i + 1
        if code == 0 then style := Style.null
        else if let some s := sgrStyleMap code then style := style ++ Style.parse! s
        else if code == 38 || code == 48 then
          let fg := code == 38
          let mkStyle (c : Color) : Style := if fg then Style.fromColor (some c) else Style.fromColor none (some c)
          if i < codes.size then
            let colorType := codes[i]!
            i := i + 1
            if colorType == 5 then
              if i < codes.size then
                style := style ++ mkStyle (Color.fromAnsi codes[i]!)
                i := i + 1
            else if colorType == 2 then
              if i + 3 ≤ codes.size then
                style := style ++ mkStyle (Color.fromRgb codes[i]! codes[i+1]! codes[i+2]!)
                i := i + 3
              else i := codes.size
    | .other => pure ()
  return (text, style)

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
