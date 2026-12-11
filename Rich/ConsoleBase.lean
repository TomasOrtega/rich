import Std.Data.HashMap
import Rich.Text
import Rich.Markup
import Rich.Theme
import Rich.Highlighter
import Rich.DateTime

/-!
# Console core

The `Console` type, `ConsoleOptions`, and the `Renderable` protocol
(rich `console.py`, `measure.py`, `protocol.py`).

A renderable is anything that can produce segments for a given console and
options. In Python this is duck-typed (`__rich_console__`, `__rich_measure__`);
in Lean it is the `Renderable` type, with a `ToRenderable` class to convert
widgets. A custom renderable supplies a `render` function and optionally a
`measure` function:

```lean
def hello : Renderable := .custom {
  render := fun console options => #[Segment.plain "hello", Segment.line]
  measure := some fun _ _ => ⟨5, 5⟩ }
```

Where a Python renderable would `yield` another renderable, a Lean renderable
calls `console.renderChild child options` (which resets the height, as rich does
for yielded renderables) and concatenates the segments.
-/

namespace Rich

/-- Width and height of the console in cells/lines. -/
structure ConsoleDimensions where
  width : Nat
  height : Nat
  deriving BEq, Repr, Inhabited

/-- Options that control how a renderable is rendered (rich `ConsoleOptions`). -/
structure ConsoleOptions where
  size : ConsoleDimensions
  legacyWindows : Bool := false
  minWidth : Nat
  maxWidth : Nat
  isTerminal : Bool
  encoding : String := "utf-8"
  maxHeight : Nat
  justify : Option JustifyMethod := none
  overflow : Option OverflowMethod := none
  noWrap : Option Bool := some false
  highlight : Option Bool := none
  markup : Option Bool := none
  height : Option Nat := none
  deriving Repr, Inhabited

namespace ConsoleOptions
/-- True if the output encoding can't display Unicode box characters. -/
def asciiOnly (o : ConsoleOptions) : Bool := !o.encoding.startsWith "utf"
def updateWidth (o : ConsoleOptions) (width : Nat) : ConsoleOptions := { o with minWidth := width, maxWidth := width }
def updateHeight (o : ConsoleOptions) (height : Nat) : ConsoleOptions := { o with maxHeight := height, height := some height }
def resetHeight (o : ConsoleOptions) : ConsoleOptions := { o with height := none }
def updateDimensions (o : ConsoleOptions) (width height : Nat) : ConsoleOptions :=
  { o with minWidth := width, maxWidth := width, height := some height, maxHeight := height }
/-- Update options (rich `ConsoleOptions.update`). For `Option (Option _)` arguments, `none`
means "no change" and `some v` sets the field to `v`. -/
def update (o : ConsoleOptions) (width : Option Nat := none) (minWidth : Option Nat := none)
    (maxWidth : Option Nat := none) (justify : Option (Option JustifyMethod) := none)
    (overflow : Option (Option OverflowMethod) := none) (noWrap : Option (Option Bool) := none)
    (highlight : Option (Option Bool) := none) (markup : Option (Option Bool) := none)
    (height : Option (Option Nat) := none) : ConsoleOptions := Id.run do
  let mut o := o
  if let some w := width then o := { o with minWidth := w, maxWidth := w }
  if let some w := minWidth then o := { o with minWidth := w }
  if let some w := maxWidth then o := { o with maxWidth := w }
  if let some j := justify then o := { o with justify := j }
  if let some v := overflow then o := { o with overflow := v }
  if let some v := noWrap then o := { o with noWrap := v }
  if let some v := highlight then o := { o with highlight := v }
  if let some v := markup then o := { o with markup := v }
  if let some h := height then
    match h with
    | some h => o := { o with maxHeight := h, height := some h }
    | none => o := { o with height := none }
  return o
end ConsoleOptions

/-- A hook that can rewrite the renderables of each print or log (rich
`RenderHook.process_renderables`; used by `Live` to keep its display below printed output).
Each renderable arrives already rendered with the print's options (also passed to the hook,
for any renderables the hook adds); the print's `style` is applied to each returned group
afterwards, as rich applies it to each renderable. -/
abbrev RenderHook := ConsoleOptions → Array (Array Segment) → IO (Array (Array Segment))

/-- Output buffered by one thread (rich `ConsoleThreadLocals`). -/
structure ConsoleBufferState where
  buffer : Array Segment := #[]
  bufferIndex : Nat := 0

/-- Mutable console state. -/
structure ConsoleState where
  /-- Capture and buffer contexts belong to the thread that entered them. -/
  threadBuffers : Std.HashMap UInt64 ConsoleBufferState := {}
  recordBuffer : Array Segment := #[]
  themeStack : ThemeStack := default
  isAltScreen : Bool := false
  liveCount : Nat := 0
  renderHooks : Array RenderHook := #[]
  quiet : Bool := false
  /-- The last time column shown by `Console.log` (rich `LogRender._last_time`). -/
  logLastTime : Option Text := none

/-- A terminal console (rich `Console`).

Configuration fields are immutable; mutable state (output buffer, record buffer,
theme stack, …) lives behind `state`. `size` and `styles` are snapshots taken
when the console is created and refreshed at the start of each print, so that
pure render functions can use them. -/
structure Console where
  file : IO.FS.Stream
  colorSystem : Option ColorSystem
  isTerminal : Bool
  isDumbTerminal : Bool
  isInteractive : Bool
  isJupyter : Bool := false
  legacyWindows : Bool := false
  /-- Size snapshot (see `Console.refresh`). -/
  size : ConsoleDimensions
  widthOverride : Option Nat := none
  heightOverride : Option Nat := none
  softWrap : Bool := false
  tabSize : Nat := 8
  record : Bool := false
  markup : Bool := true
  emoji : Bool := true
  emojiVariant : Option EmojiVariant := none
  highlight : Bool := true
  highlighter : Highlighter := ReprHighlighter
  safeBox : Bool := true
  style : Option StyleLike := none
  noColor : Bool := false
  stderr : Bool := false
  encoding : String := "utf-8"
  logTime : Bool := true
  logPath : Bool := true
  logTimeFormat : String := "[%X]"
  /-- Environment override (rich `_environ`); `none` uses the process environment. -/
  environ : Option (List (String × String)) := none
  /-- Snapshot of the current theme's styles. -/
  styles : Std.HashMap String Style := DEFAULT_STYLES.get
  state : IO.Ref ConsoleState
  /-- Monotonic clock in seconds (rich `get_time`). -/
  getTime : IO Float := do return (← IO.monoNanosNow).toFloat / 1.0e9
  /-- Current local date and time, used by `Console.log` (rich `get_datetime`). -/
  getDatetime : IO DateTime := DateTime.now

namespace Console

def width (c : Console) : Nat := c.size.width
def height (c : Console) : Nat := c.size.height

/-- Default options for rendering (rich `Console.options`). -/
def options (c : Console) : ConsoleOptions :=
  { size := c.size, maxHeight := c.size.height, legacyWindows := c.legacyWindows, minWidth := 1,
    maxWidth := c.size.width, encoding := c.encoding, isTerminal := c.isTerminal }

/-- Resolve a style or style name (rich `get_style`); unknown or invalid names give `default`
(or the null style). -/
def getStyle (c : Console) (s : StyleLike) (default : Option StyleLike := none) : Style :=
  match s with
  | .style st => st
  | .name n =>
    match c.styles.get? n with
    | some st => st
    | none => match Style.parse? n with
      | .ok st => st
      | .error _ => match default with
        | some (.style d) => d
        | some (.name d) => match c.styles.get? d with
          | some st => st
          | none => (Style.parse? d).toOption.getD Style.null
        | none => Style.null

/-- Resolve a style, failing with an error message if it can't be parsed. -/
def getStyle? (c : Console) (s : StyleLike) : Except String Style :=
  match s with
  | .style st => .ok st
  | .name n => match c.styles.get? n with
    | some st => .ok st
    | none => match Style.parse? n with
      | .ok st => .ok st
      | .error e => .error s!"Failed to get style '{n}'; {e}"

/-- Convert a string to `Text`, processing markup, emoji and highlighting according to the
console settings (rich `render_str`). Fails on invalid markup. -/
def renderStr? (c : Console) (text : String) (style : StyleLike := .none)
    (justify : Option JustifyMethod := none) (overflow : Option OverflowMethod := none)
    (emoji : Option Bool := none) (markup : Option Bool := none) (highlight : Option Bool := none)
    (highlighter : Option Highlighter := none) : Except String Text := do
  let emojiEnabled := emoji == some true || (emoji.isNone && c.emoji)
  let markupEnabled := markup == some true || (markup.isNone && c.markup)
  let highlightEnabled := highlight == some true || (highlight.isNone && c.highlight)
  let richText ←
    if markupEnabled then do
      let t ← Markup.render? text style emojiEnabled c.emojiVariant
      pure { t with justify, overflow }
    else
      pure (Text.new (if emojiEnabled then Emoji.replace text c.emojiVariant else text) style justify overflow)
  if highlightEnabled then
    let h := highlighter.getD c.highlighter
    return (h.highlight (Text.new richText.plain)).copyStyles richText
  return richText

/-- Like `renderStr?`, but invalid markup is rendered as plain text. -/
def renderStr (c : Console) (text : String) (style : StyleLike := .none)
    (justify : Option JustifyMethod := none) (overflow : Option OverflowMethod := none)
    (emoji : Option Bool := none) (markup : Option Bool := none) (highlight : Option Bool := none)
    (highlighter : Option Highlighter := none) : Text :=
  match c.renderStr? text style justify overflow emoji markup highlight highlighter with
  | .ok t => t
  | .error _ => c.renderStr? text style justify overflow emoji (some false) highlight highlighter |>.toOption.getD (Text.new text)

end Console

namespace Text
/-- Wrap text using the console's styles (rich `Text.wrap`). -/
def wrap (t : Text) (c : Console) (width : Nat) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (tabSize : Nat := 8) (noWrap : Option Bool := none) : Lines :=
  t.wrapWith (c.getStyle ·) width justify overflow tabSize noWrap

/-- Render text with the console's styles (rich `Text.render`). -/
def renderWith (t : Text) (c : Console) (end_ : String := "") : Array Segment :=
  t.render (c.getStyle ·) end_

/-- Render text as a renderable: wrap to the available width, then render (rich `Text.__rich_console__`). -/
def richConsole (t : Text) (c : Console) (o : ConsoleOptions) : Array Segment :=
  let tabSize := t.tabSize.getD c.tabSize
  let justify := (t.justify <|> o.justify).getD .default
  let overflow := (t.overflow <|> o.overflow).getD .fold
  let lines := t.wrap c o.maxWidth (some justify) (some overflow) (if tabSize == 0 then 8 else tabSize)
    (some (pickBool [t.noWrap, o.noWrap, some false]))
  let allLines := (Text.new "\n").join lines.lines
  allLines.renderWith c t.end_
end Text

/-- A string (interpreted as markup where rich does so) or a `Text` (rich `TextType`). -/
inductive TextType where
  | str (s : String)
  | text (t : Text)
  deriving Inhabited

instance : Coe String TextType := ⟨.str⟩
instance : Coe Text TextType := ⟨.text⟩

namespace TextType
/-- Plain text of either form. -/
def plain : TextType → String
  | .str s => s
  | .text t => t.plain
/-- Convert as rich's `Text.from_markup(x) if isinstance(x, str) else x.copy()`. -/
def toTextMarkup : TextType → Text
  | .str s => Text.fromMarkup s
  | .text t => t
/-- Convert as rich's `console.render_str(x, style=…) if isinstance(x, str) else x`. -/
def render (c : Console) (t : TextType) (style : StyleLike := .none) : Text :=
  match t with
  | .str s => c.renderStr s style
  | .text t => t
/-- Is the text empty? -/
def isEmpty : TextType → Bool
  | .str s => s.isEmpty
  | .text t => t.isEmpty
end TextType

/-- A renderable defined by functions (rich: an object with `__rich_console__`/`__rich_measure__`). -/
structure CustomRenderable where
  render : Console → ConsoleOptions → Array Segment
  measure : Option (Console → ConsoleOptions → Measurement) := none

instance : Inhabited CustomRenderable := ⟨⟨fun _ _ => #[], none⟩⟩

/-- Anything rich can render: a markup string, a `Text`, or a custom renderable. -/
inductive Renderable where
  | str (s : String)
  | text (t : Text)
  | custom (r : CustomRenderable)
  deriving Inhabited

/-- Conversion of widgets to renderables (rich's `__rich__` / `__rich_console__` protocol). -/
class ToRenderable (α : Type) where
  toRenderable : α → Renderable

instance : ToRenderable Renderable := ⟨id⟩
instance : ToRenderable String := ⟨.str⟩
instance : ToRenderable Text := ⟨.text⟩
instance : Coe String Renderable := ⟨.str⟩
instance : Coe Text Renderable := ⟨.text⟩

namespace Renderable
/-- Build a renderable from a render function and optional measure function. -/
def ofFn (render : Console → ConsoleOptions → Array Segment)
    (measure : Option (Console → ConsoleOptions → Measurement) := none) : Renderable :=
  .custom ⟨render, measure⟩
/-- Convert any renderable value. -/
def of [ToRenderable α] (x : α) : Renderable := ToRenderable.toRenderable x
/-- A renderable that produces fixed segments. -/
def ofSegments (segs : Array Segment) : Renderable := .custom ⟨fun _ _ => segs, none⟩
end Renderable

namespace Console

/-- Render a renderable to segments (rich `Console.render`). -/
def render (c : Console) (r : Renderable) (options : Option ConsoleOptions := none) : Array Segment :=
  let o := options.getD c.options
  if o.maxWidth < 1 then #[] else
  match r with
  | .str s => (c.renderStr s (highlight := o.highlight) (markup := o.markup)).richConsole c o
  | .text t => t.richConsole c o
  | .custom cr => cr.render c o

/-- Render a child renderable, as rich does for renderables yielded from `__rich_console__`
(the height is reset). -/
@[inline] def renderChild (c : Console) (r : Renderable) (o : ConsoleOptions) : Array Segment :=
  c.render r (some o.resetHeight)

/-- Measure the minimum and maximum width of a renderable (rich `Measurement.get`). -/
def measure (c : Console) (r : Renderable) (options : Option ConsoleOptions := none) : Measurement :=
  let o := options.getD c.options
  let maxWidth := o.maxWidth
  if maxWidth < 1 then ⟨0, 0⟩ else
  let get (f : Console → ConsoleOptions → Measurement) : Measurement :=
    let w := (f c o).normalize.withMaximum maxWidth
    if w.maximum < 1 then ⟨0, 0⟩ else w.normalize
  match r with
  | .str s => get fun c o => (c.renderStr s (markup := o.markup) (highlight := some false)).measure
  | .text t => get fun _ _ => t.measure
  | .custom cr => match cr.measure with
    | some f => get f
    | none => ⟨0, maxWidth⟩

/-- Combined measurement of several renderables (rich `measure_renderables`). -/
def measureRenderables (c : Console) (o : ConsoleOptions) (rs : Array Renderable) : Measurement :=
  if rs.isEmpty then ⟨0, 0⟩ else
  let ms := rs.map (c.measure · (some o))
  ⟨ms.foldl (fun acc m => max acc m.minimum) 0, ms.foldl (fun acc m => max acc m.maximum) 0⟩

/-- Render to lines of segments, each cropped/padded to the width (rich `render_lines`). -/
def renderLines (c : Console) (r : Renderable) (options : Option ConsoleOptions := none)
    (style : Option Style := none) (pad := true) (newLines := false) : Array (Array Segment) := Id.run do
  let o := options.getD c.options
  let mut rendered := c.render r (some o)
  if let some st := style then
    if !st.isNull then rendered := Segment.applyStyle rendered (some st)
  let mut lines := Segment.splitAndCropLines rendered o.maxWidth style pad newLines
  if let some h := o.height then
    lines := lines.extract 0 h
    if lines.size < h then
      let padLine : Array Segment :=
        if newLines then #[⟨"".pushn ' ' o.maxWidth, style, none⟩, Segment.line]
        else #[⟨"".pushn ' ' o.maxWidth, style, none⟩]
      lines := lines ++ Array.replicate (h - lines.size) padLine
  return lines

end Console
end Rich
