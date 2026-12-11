import Rich.ConsoleBase
import Rich.Regex

/-!
# ANSI decoding

Convert text containing ANSI escape codes (SGR styles and OSC 8 hyperlinks) into `Text`
(rich `ansi.py`, and `Text.from_ansi`).

```lean
let t := Text.fromAnsi "\x1b[1mbold\x1b[0m and \x1b[31mred\x1b[0m"
let (lines, decoder) := AnsiDecoder.new.decode "line 1\nline \x1b[4m2"
```

The Python decoder is a stateful object whose `decode` is a generator; here `decode` and
`decodeLine` return the decoded text together with the updated decoder (whose `style`
carries over to the next call, as in rich).

rich marks a style updated by an OSC 8 link as "not null" even when it ends up with no
attributes (`Style.update_link` sets `_null = False`), which affects whether later text gets
a span. Lean's `Style` has no such flag, so such a style is represented with
`metaData := some ""` (see `AnsiDecoder.updateLink`); it renders exactly like rich's.
-/

namespace Rich

/-- A token of ANSI-encoded text (rich `_AnsiToken`): plain text, or an SGR parameter string,
or an OSC payload. As in rich, a plain-text token has `sgr = some ""` and `osc = some ""`. -/
structure AnsiToken where
  plain : String := ""
  sgr : Option String := some ""
  osc : Option String := some ""
  deriving Repr, BEq, Inhabited

/-- rich `re_ansi` (verbose mode). -/
def reAnsi : Thunk Regex.Regex := Thunk.mk fun _ =>
  Regex.compile! "\n(?:\\x1b[0-?])|\n(?:\\x1b\\](.*?)\\x1b\\\\)|\n(?:\\x1b([(@-Z\\\\-_]|\\[[0-?]*[ -/]*[@-~]))\n"
    { verbose := true }

/-- Tokenize a string into plain text and ANSI codes (rich `_ansi_tokenize`). -/
def ansiTokenize (ansiText : String) : Array AnsiToken := Id.run do
  let cs := Regex.toChars ansiText
  let mut out : Array AnsiToken := #[]
  let mut position := 0
  for m in reAnsi.get.finditerChars cs do
    let start := m.start
    let stop := m.stop
    let osc := (m.group 1).map fun (a, b) => Regex.sliceChars cs a b
    let sgr := (m.group 2).map fun (a, b) => Regex.sliceChars cs a b
    if start > position then out := out.push { plain := Regex.sliceChars cs position start }
    match sgr with
    | some s =>
      if !s.isEmpty then
        if s == "(" then
          position := stop + 1
          continue
        if s.endsWith "m" then
          let n := s.length
          out := out.push { plain := "", sgr := some (slice s 1 (n - 1)), osc }
      else out := out.push { plain := "", sgr, osc }
    | none => out := out.push { plain := "", sgr, osc }
    position := stop
  if position < cs.size then out := out.push { plain := Regex.sliceChars cs position cs.size }
  return out

/-- rich `SGR_STYLE_MAP`. -/
def sgrStyleDefinition? : Nat → Option String
  | 1 => some "bold" | 2 => some "dim" | 3 => some "italic" | 4 => some "underline"
  | 5 => some "blink" | 6 => some "blink2" | 7 => some "reverse" | 8 => some "conceal"
  | 9 => some "strike" | 21 => some "underline2" | 22 => some "not dim not bold"
  | 23 => some "not italic" | 24 => some "not underline" | 25 => some "not blink"
  | 26 => some "not blink2" | 27 => some "not reverse" | 28 => some "not conceal"
  | 29 => some "not strike"
  | 30 => some "color(0)" | 31 => some "color(1)" | 32 => some "color(2)" | 33 => some "color(3)"
  | 34 => some "color(4)" | 35 => some "color(5)" | 36 => some "color(6)" | 37 => some "color(7)"
  | 39 => some "default"
  | 40 => some "on color(0)" | 41 => some "on color(1)" | 42 => some "on color(2)"
  | 43 => some "on color(3)" | 44 => some "on color(4)" | 45 => some "on color(5)"
  | 46 => some "on color(6)" | 47 => some "on color(7)" | 49 => some "on default"
  | 51 => some "frame" | 52 => some "encircle" | 53 => some "overline"
  | 54 => some "not frame not encircle" | 55 => some "not overline"
  | 90 => some "color(8)" | 91 => some "color(9)" | 92 => some "color(10)" | 93 => some "color(11)"
  | 94 => some "color(12)" | 95 => some "color(13)" | 96 => some "color(14)" | 97 => some "color(15)"
  | 100 => some "on color(8)" | 101 => some "on color(9)" | 102 => some "on color(10)"
  | 103 => some "on color(11)" | 104 => some "on color(12)" | 105 => some "on color(13)"
  | 106 => some "on color(14)" | 107 => some "on color(15)"
  | _ => none

/-- Parsed styles of `SGR_STYLE_MAP`, indexed by code (0–107). -/
def sgrStyles : Thunk (Array (Option Style)) := Thunk.mk fun _ =>
  (Array.range 108).map fun n => (sgrStyleDefinition? n).map Style.parse!

/-- Decodes ANSI escape codes into `Text` (rich `AnsiDecoder`). -/
structure AnsiDecoder where
  /-- The current style, carried across lines. -/
  style : Style := Style.null
  deriving Inhabited

namespace AnsiDecoder

def new : AnsiDecoder := {}

/-- rich `Style.update_link`, which always produces a non-null style (see module docs). -/
def updateLink (s : Style) (link : Option String) : Style :=
  let s := s.updateLink link
  if s.isNull then { s with metaData := some "" } else s

/-- Apply SGR parameters (e.g. `"1;31"`) to a style. -/
def applySgr (style : Style) (sgr : String) : Style := Id.run do
  let codes : Array Nat := ((sgr.splitOn ";").filter fun c => c.all Char.isDigit).toArray.map fun c =>
    if c.isEmpty then 0 else min 255 c.toNat!
  let n := codes.size
  let mut style := style
  let mut i := 0
  while i < n do
    let code := codes[i]!
    i := i + 1
    if code == 0 then style := Style.null
    else if let some (some st) := sgrStyles.get[code]? then style := style ++ st
    else if code == 38 || code == 48 then
      let fg := code == 38
      if i < n then
        let colorType := codes[i]!
        i := i + 1
        if colorType == 5 then
          if i < n then
            let col := Color.fromAnsi codes[i]!
            i := i + 1
            style := style ++ (if fg then Style.fromColor (some col) else Style.fromColor none (some col))
        else if colorType == 2 then
          if i + 2 < n then
            let col := Color.fromRgb codes[i]! codes[i+1]! codes[i+2]!
            i := i + 3
            style := style ++ (if fg then Style.fromColor (some col) else Style.fromColor none (some col))
          else i := n
  return style

/-- Decode a single line (rich `AnsiDecoder.decode_line`). Returns the text and the updated decoder. -/
def decodeLine (d : AnsiDecoder) (line : String) : Text × AnsiDecoder := Id.run do
  let line := (line.splitOn "\r").getLast!
  let mut text := Text.new ""
  let mut style := d.style
  for tok in ansiTokenize line do
    if !tok.plain.isEmpty then
      text := text.appendStr tok.plain (.style style)
    else if let some osc := tok.osc then
      if osc.startsWith "8;" then
        let rest := sliceFrom osc 2
        match rest.splitOn ";" with
        | _ :: link :: more =>
          let link := ";".intercalate (link :: more)
          style := updateLink style (if link.isEmpty then none else some link)
        | _ => pure ()
    else if let some sgr := tok.sgr then
      style := applySgr style sgr
  return (text, { style })

/-- Decode text with ANSI codes into lines (rich `AnsiDecoder.decode`). -/
def decode (d : AnsiDecoder) (terminalText : String) : Array Text × AnsiDecoder := Id.run do
  let mut d := d
  let mut out : Array Text := #[]
  for line in terminalText.splitOn "\n" do
    let (t, d') := d.decodeLine line
    out := out.push t
    d := d'
  return (out, d)

end AnsiDecoder

namespace Text

/-- Create a `Text` from a string containing ANSI escape codes (rich `Text.from_ansi`). -/
def fromAnsi (text : String) (style : StyleLike := .none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none) (end_ := "\n")
    (tabSize : Option Nat := some 8) : Text :=
  let joiner := Text.new "\n" style justify overflow noWrap end_ tabSize
  (joiner.join (AnsiDecoder.new.decode text).1)

end Text
end Rich
