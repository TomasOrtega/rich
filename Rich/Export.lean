import Std.Data.HashMap
import Rich.Console
import Rich.PyFloat
import Rich.PyRepr
import Rich.Data.ExportFormat

/-!
# HTML and SVG export

`Console.exportHtml`, `saveHtml`, `exportSvg` and `saveSvg` (the `export_*` / `save_*`
methods of rich's `console.py`) for consoles created with `record := true`.
`exportText`/`saveText` are in the core `Rich.Console`.

```lean
let console ← Console.new (record := true)
console.print "[bold red]Hello[/]"
IO.FS.writeFile "out.svg" (← console.exportSvg (title := "Example"))
```

Also here, because the default SVG `unique_id` hashes them: Python `repr()` of `Segment`,
`Style`, `Color`, `ColorTriplet` and `ColorType` (`Segment.pyRepr` etc.), `html.escape`
(`htmlEscape`), `zlib.adler32` (`adler32`) and a minimal `str.format` for the templates
(`pyFormat`).

Differences from Python: a style's `meta` (Textual event metadata) is not included in
`Style.pyRepr` (Lean styles keep it as an opaque string). `fontAspectRatio` is a `Float`, so
`char_width` is always formatted as a float (rich would print an integer if passed an `int`).
`pyFormat` supports plain `{name}` fields (all the templates use) but no format specs.
-/

namespace Rich

/-- Python `html.escape(s)` (with `quote=True`). -/
def htmlEscape (s : String) : String := Id.run do
  if !s.any (fun c => c == '&' || c == '<' || c == '>' || c == '"' || c == '\'') then return s
  let mut out := ""
  for c in s.toList do
    match c with
    | '&' => out := out ++ "&amp;"
    | '<' => out := out ++ "&lt;"
    | '>' => out := out ++ "&gt;"
    | '"' => out := out ++ "&quot;"
    | '\'' => out := out ++ "&#x27;"
    | c => out := out.push c
  return out

/-- Python `zlib.adler32(data)`. -/
def adler32 (data : ByteArray) : Nat := Id.run do
  let mut a : UInt32 := 1
  let mut b : UInt32 := 0
  for byte in data do
    a := (a + byte.toUInt32) % 65521
    b := (b + a) % 65521
  return b.toNat * 65536 + a.toNat

/-- Python `str.format(**kwargs)` for templates with plain `{name}` fields and `{{`/`}}` escapes. -/
def pyFormat (template : String) (args : List (String × String)) : Except String String := do
  let mut out := ""
  let mut cs := template.toList
  while true do
    match cs with
    | [] => break
    | '{' :: '{' :: rest => out := out.push '{'; cs := rest
    | '}' :: '}' :: rest => out := out.push '}'; cs := rest
    | '{' :: rest =>
      let field := rest.takeWhile (· != '}')
      let after := rest.dropWhile (· != '}')
      match after with
      | '}' :: rest' =>
        let name := String.ofList field
        if name.any (fun c => c == ':' || c == '!' || c == '{') then
          throw s!"unsupported format field '{name}'"
        match args.find? (·.1 == name) with
        | some (_, v) => out := out ++ v
        | none => throw s!"KeyError: {PyRepr.pyStrRepr name}"
        cs := rest'
      | _ => throw "expected '}' before end of string"
    | '}' :: _ => throw "Single '}' encountered in format string"
    | c :: rest => out := out.push c; cs := rest
  return out

namespace ColorTriplet
/-- Python `repr()`, e.g. `ColorTriplet(red=255, green=0, blue=0)`. -/
def pyRepr (t : ColorTriplet) : String := s!"ColorTriplet(red={t.red}, green={t.green}, blue={t.blue})"
end ColorTriplet

namespace ColorType
/-- Python `repr()`, e.g. `ColorType.TRUECOLOR`. -/
def pyRepr : ColorType → String
  | .default => "ColorType.DEFAULT" | .standard => "ColorType.STANDARD"
  | .eightBit => "ColorType.EIGHT_BIT" | .truecolor => "ColorType.TRUECOLOR"
  | .windows => "ColorType.WINDOWS"
end ColorType

namespace Color
/-- Python `repr()`, e.g. `Color('red', ColorType.STANDARD, number=1)`. -/
def pyRepr (c : Color) : String :=
  let parts := #[PyRepr.pyStrRepr c.name, c.type.pyRepr]
  let parts := match c.number with | some n => parts.push s!"number={n}" | none => parts
  let parts := match c.triplet with | some t => parts.push s!"triplet={t.pyRepr}" | none => parts
  "Color(" ++ ", ".intercalate parts.toList ++ ")"
end Color

namespace Style
/-- Python `repr()`, e.g. `Style(color=Color('red', ColorType.STANDARD, number=1), bold=True)`. -/
def pyRepr (s : Style) : String := Id.run do
  let mut parts : Array String := #[]
  if let some c := s.color then parts := parts.push s!"color={c.pyRepr}"
  if let some c := s.bgcolor then parts := parts.push s!"bgcolor={c.pyRepr}"
  for a in #[Attr.bold, .dim, .italic, .underline, .blink, .blink2, .reverse, .conceal, .strike,
      .underline2, .frame, .encircle] do
    if let some v := s.get a then parts := parts.push s!"{a.name}={PyRepr.pyBoolRepr v}"
  if let some l := s.link then parts := parts.push s!"link={PyRepr.pyStrRepr l}"
  return "Style(" ++ ", ".intercalate parts.toList ++ ")"
end Style

namespace ControlCode
private def typeRepr (name : String) (n : Nat) : String := s!"<ControlType.{name}: {n}>"
/-- Python `repr()` of the control tuple, e.g. `(<ControlType.CURSOR_MOVE_TO: 14>, 1, 2)`. -/
def pyRepr : ControlCode → String
  | .bell => s!"({typeRepr "BELL" 1},)"
  | .carriageReturn => s!"({typeRepr "CARRIAGE_RETURN" 2},)"
  | .home => s!"({typeRepr "HOME" 3},)"
  | .clear => s!"({typeRepr "CLEAR" 4},)"
  | .showCursor => s!"({typeRepr "SHOW_CURSOR" 5},)"
  | .hideCursor => s!"({typeRepr "HIDE_CURSOR" 6},)"
  | .enableAltScreen => s!"({typeRepr "ENABLE_ALT_SCREEN" 7},)"
  | .disableAltScreen => s!"({typeRepr "DISABLE_ALT_SCREEN" 8},)"
  | .cursorUp n => s!"({typeRepr "CURSOR_UP" 9}, {n})"
  | .cursorDown n => s!"({typeRepr "CURSOR_DOWN" 10}, {n})"
  | .cursorForward n => s!"({typeRepr "CURSOR_FORWARD" 11}, {n})"
  | .cursorBackward n => s!"({typeRepr "CURSOR_BACKWARD" 12}, {n})"
  | .cursorMoveToColumn x => s!"({typeRepr "CURSOR_MOVE_TO_COLUMN" 13}, {x})"
  | .cursorMoveTo x y => s!"({typeRepr "CURSOR_MOVE_TO" 14}, {x}, {y})"
  | .eraseInLine m => s!"({typeRepr "ERASE_IN_LINE" 15}, {m})"
  | .setWindowTitle t => s!"({typeRepr "SET_WINDOW_TITLE" 16}, {PyRepr.pyStrRepr t})"
end ControlCode

namespace Segment
/-- Python `repr()`, e.g. `Segment('hi', Style(bold=True))`. -/
def pyRepr (s : Segment) : String :=
  let styleRepr := match s.style with | some st => st.pyRepr | none => "None"
  match s.control with
  | none => match s.style with
    | some _ => s!"Segment({PyRepr.pyStrRepr s.text}, {styleRepr})"
    | none => s!"Segment({PyRepr.pyStrRepr s.text})"
  | some codes =>
    s!"Segment({PyRepr.pyStrRepr s.text}, {styleRepr}, [{", ".intercalate (codes.toList.map ControlCode.pyRepr)}])"
end Segment

namespace Console

private def requireRecord (c : Console) : IO Unit := do
  if !c.record then
    throw (IO.userError "To export console contents set record=True in the constructor or instance")

/-- Recorded output as HTML (rich `Console.export_html`). With `inlineStyles` the CSS goes in
`style` attributes, otherwise in a stylesheet with classes `r1`, `r2`, …. `codeFormat` is a
template with `{code}`, `{stylesheet}`, `{foreground}` and `{background}` fields
(default `Rich.Data.consoleHtmlFormat`). -/
def exportHtml (c : Console) (theme : Option TerminalTheme := none) (clear := true)
    (codeFormat : Option String := none) (inlineStyles := false) : IO String := do
  requireRecord c
  let theme := theme.getD TerminalTheme.DEFAULT
  let segments := Segment.filterControl (Segment.simplify (← c.recordBuffer))
  let mut fragments : Array String := #[]
  let mut stylesheet := ""
  if inlineStyles then
    for seg in segments do
      let mut text := htmlEscape seg.text
      if let some style := seg.style then
        if !style.isNull then
          let rule := style.getHtmlStyle theme
          if let some link := style.link then
            if !link.isEmpty then text := s!"<a href=\"{link}\">{text}</a>"
          if !rule.isEmpty then text := s!"<span style=\"{rule}\">{text}</span>"
      fragments := fragments.push text
  else
    let mut styles : Std.HashMap String Nat := {}
    let mut order : Array String := #[]
    for seg in segments do
      let mut text := htmlEscape seg.text
      if let some style := seg.style then
        if !style.isNull then
          let rule := style.getHtmlStyle theme
          let number ← match styles.get? rule with
            | some n => pure n
            | none =>
              let n := styles.size + 1
              styles := styles.insert rule n
              order := order.push rule
              pure n
          let link := (style.link.filter (!·.isEmpty))
          match link with
          | some l => text := s!"<a class=\"r{number}\" href=\"{l}\">{text}</a>"
          | none => text := s!"<span class=\"r{number}\">{text}</span>"
      fragments := fragments.push text
    let rules := order.filterMap fun rule =>
      if rule.isEmpty then none else some s!".r{styles.getD rule 0} \{{rule}}"
    stylesheet := "\n".intercalate rules.toList
  let template := codeFormat.getD Rich.Data.consoleHtmlFormat
  let rendered ← match pyFormat template [("code", String.join fragments.toList), ("stylesheet", stylesheet),
      ("foreground", theme.foregroundColor.hex), ("background", theme.backgroundColor.hex)] with
    | .ok s => pure s
    | .error e => throw (IO.userError e)
  if clear then let _ ← c.recordBuffer (clear := true)
  return rendered

/-- Save recorded output as HTML (rich `Console.save_html`). -/
def saveHtml (c : Console) (path : System.FilePath) (theme : Option TerminalTheme := none) (clear := true)
    (codeFormat : String := Rich.Data.consoleHtmlFormat) (inlineStyles := false) : IO Unit := do
  let html ← c.exportHtml theme clear (some codeFormat) inlineStyles
  IO.FS.writeFile path html

/-- Python `format(x, 'g')`. -/
private def fmtG (x : Float) : String := PyFloat.formatG x 6

/-- rich's `make_tag` inside `export_svg`. Attribute values are already stringified. -/
private def makeTag (name : String) (content : String) (attribs : List (String × String)) : String :=
  let tagAttribs := " ".intercalate (attribs.map fun (k, v) => s!"{k}=\"{v}\"")
  if content.isEmpty then s!"<{name} {tagAttribs}/>" else s!"<{name} {tagAttribs}>{content}</{name}>"

/-- rich's `escape_text` inside `export_svg`. -/
private def escapeText (s : String) : String := (htmlEscape s).replace " " "&#160;"

/-- CSS rules for a style in SVG output (rich's `get_svg_style`). -/
private def svgStyle (theme : TerminalTheme) (style : Style) : String := Id.run do
  let color := match style.color with
    | some c => if c.isDefault then theme.foregroundColor else c.getTruecolor theme
    | none => theme.foregroundColor
  let bgcolor := match style.bgcolor with
    | some c => if c.isDefault then theme.backgroundColor else c.getTruecolor theme
    | none => theme.backgroundColor
  let (color, bgcolor) := if style.has .reverse then (bgcolor, color) else (color, bgcolor)
  let color := if style.has .dim then blendRgb color bgcolor 0.4 else color
  let mut rules : Array String := #[s!"fill: {color.hex}"]
  if style.has .bold then rules := rules.push "font-weight: bold"
  if style.has .italic then rules := rules.push "font-style: italic;"
  if style.has .underline then rules := rules.push "text-decoration: underline;"
  if style.has .strike then rules := rules.push "text-decoration: line-through;"
  return ";".intercalate rules.toList

/-- The default `unique_id` of `exportSvg`: `"terminal-"` and the Adler-32 checksum of the
segments' Python reprs followed by the title. -/
def svgUniqueId (segments : Array Segment) (title : String) : String :=
  let reprs := String.join (segments.toList.map Segment.pyRepr)
  "terminal-" ++ toString (adler32 (reprs ++ title).toUTF8)

/-- Recorded output as an SVG image of a terminal window (rich `Console.export_svg`).
`codeFormat` is a template (default `Rich.Data.consoleSvgFormat`); `uniqueId` prefixes CSS
classes and ids (default: a hash of the content and title). -/
def exportSvg (c : Console) (title := "Rich") (theme : Option TerminalTheme := none) (clear := true)
    (codeFormat : String := Rich.Data.consoleSvgFormat) (fontAspectRatio : Float := 0.61)
    (uniqueId : Option String := none) : IO String := do
  requireRecord c
  let theme := theme.getD TerminalTheme.SVG_EXPORT
  let width := (← c.getSize).width
  let charHeight : Nat := 20
  let charWidth : Float := (charHeight.toFloat) * fontAspectRatio
  let lineHeight : Float := (charHeight.toFloat) * 1.22
  let marginTop : Nat := 1
  let marginRight : Nat := 1
  let marginBottom : Nat := 1
  let marginLeft : Nat := 1
  let paddingTop : Nat := 40
  let paddingRight : Nat := 8
  let paddingBottom : Nat := 8
  let paddingLeft : Nat := 8
  let paddingWidth := paddingLeft + paddingRight
  let paddingHeight := paddingTop + paddingBottom
  let marginWidth := marginLeft + marginRight
  let marginHeight := marginTop + marginBottom
  let segments := Segment.filterControl (← c.recordBuffer (clear := clear))
  let uniqueId := uniqueId.getD (svgUniqueId segments title)
  let mut textBackgrounds : Array String := #[]
  let mut textGroup : Array String := #[]
  let mut classes : Std.HashMap String Nat := {}
  let mut classOrder : Array String := #[]
  let mut styleCache : Std.HashMap Style String := {}
  let mut y := 0
  let lines := Segment.splitAndCropLines segments width
  for idx in [0:lines.size] do
    y := idx
    let line := lines[idx]!
    let mut x := 0
    for seg in line do
      let text := seg.text
      let style := match seg.style with | some s => if s.isNull then Style.null else s | none => Style.null
      let rules ← match styleCache.get? style with
        | some r => pure r
        | none =>
          let r := svgStyle theme style
          styleCache := styleCache.insert style r
          pure r
      if !classes.contains rules then
        classes := classes.insert rules (classes.size + 1)
        classOrder := classOrder.push rules
      let className := s!"r{classes.getD rules 0}"
      let (hasBackground, background) :=
        if style.has .reverse then
          (true, match style.color with | none => theme.foregroundColor.hex | some c => (c.getTruecolor theme).hex)
        else
          let has := match style.bgcolor with | some b => !b.isDefault | none => false
          (has, match style.bgcolor with | none => theme.backgroundColor.hex | some b => (b.getTruecolor theme).hex)
      let textLength := cellLen text
      if hasBackground then
        textBackgrounds := textBackgrounds.push (makeTag "rect" "" [
          ("fill", background), ("x", fmtG (x.toFloat * charWidth)),
          ("y", fmtG (y.toFloat * lineHeight + 1.5)), ("width", fmtG (charWidth * textLength.toFloat)),
          ("height", fmtG (lineHeight + 0.25)), ("shape-rendering", "crispEdges")])
      if !text.all (· == ' ') then
        textGroup := textGroup.push (makeTag "text" (escapeText text) [
          ("class", s!"{uniqueId}-{className}"), ("x", fmtG (x.toFloat * charWidth)),
          ("y", fmtG (y.toFloat * lineHeight + charHeight.toFloat)),
          ("textLength", fmtG (charWidth * text.length.toFloat)), ("clip-path", s!"url(#{uniqueId}-line-{y})")])
      x := x + cellLen text
  let lineOffsets := (List.range y).map fun lineNo => lineNo.toFloat * lineHeight + 1.5
  let clipLines := "\n".intercalate (lineOffsets.zipIdx.map fun (offset, lineNo) =>
    s!"<clipPath id=\"{uniqueId}-line-{lineNo}\">\n    " ++
    makeTag "rect" "" [("x", "0"), ("y", fmtG offset), ("width", fmtG (charWidth * width.toFloat)),
      ("height", fmtG (lineHeight + 0.25))] ++
    "\n            </clipPath>")
  let styles := "\n".intercalate (classOrder.toList.map fun css => s!".{uniqueId}-r{classes.getD css 0} \{ {css} }")
  let backgrounds := String.join textBackgrounds.toList
  let matrix := String.join textGroup.toList
  let terminalWidth : Nat := (width.toFloat * charWidth + paddingWidth.toFloat).ceil.toUInt64.toNat
  let terminalHeight : Float := (y + 1).toFloat * lineHeight + paddingHeight.toFloat
  let mut chrome := makeTag "rect" "" [("fill", theme.backgroundColor.hex), ("stroke", "rgba(255,255,255,0.35)"),
    ("stroke-width", "1"), ("x", toString marginLeft), ("y", toString marginTop), ("width", toString terminalWidth),
    ("height", fmtG terminalHeight), ("rx", "8")]
  if !title.isEmpty then
    chrome := chrome ++ makeTag "text" (escapeText title) [("class", s!"{uniqueId}-title"),
      ("fill", theme.foregroundColor.hex), ("text-anchor", "middle"), ("x", toString (terminalWidth / 2)),
      ("y", toString (marginTop + charHeight + 6))]
  chrome := chrome ++ "\n            <g transform=\"translate(26,22)\">\n            <circle cx=\"0\" cy=\"0\" r=\"7\" fill=\"#ff5f57\"/>\n            <circle cx=\"22\" cy=\"0\" r=\"7\" fill=\"#febc2e\"/>\n            <circle cx=\"44\" cy=\"0\" r=\"7\" fill=\"#28c840\"/>\n            </g>\n        "
  let args : List (String × String) := [
    ("unique_id", uniqueId), ("char_width", charWidth.pyRepr), ("char_height", toString charHeight),
    ("line_height", lineHeight.pyRepr), ("terminal_width", (charWidth * width.toFloat - 1.0).pyRepr),
    ("terminal_height", ((y + 1).toFloat * lineHeight - 1.0).pyRepr),
    ("width", toString (terminalWidth + marginWidth)), ("height", (terminalHeight + marginHeight.toFloat).pyRepr),
    ("terminal_x", toString (marginLeft + paddingLeft)), ("terminal_y", toString (marginTop + paddingTop)),
    ("styles", styles), ("chrome", chrome), ("backgrounds", backgrounds), ("matrix", matrix),
    ("lines", clipLines)]
  match pyFormat codeFormat args with
  | .ok s => return s
  | .error e => throw (IO.userError e)

/-- Save recorded output as SVG (rich `Console.save_svg`). -/
def saveSvg (c : Console) (path : System.FilePath) (title := "Rich") (theme : Option TerminalTheme := none)
    (clear := true) (codeFormat : String := Rich.Data.consoleSvgFormat) (fontAspectRatio : Float := 0.61)
    (uniqueId : Option String := none) : IO Unit := do
  let svg ← c.exportSvg title theme clear codeFormat fontAspectRatio uniqueId
  IO.FS.writeFile path svg

end Console
end Rich
