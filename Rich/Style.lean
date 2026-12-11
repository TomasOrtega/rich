import Rich.Color

/-!
# Styles

A `Style` is a set of terminal attributes plus optional foreground/background
colors and a hyperlink (rich `style.py`). Attributes that are unset inherit
when styles are combined with `++`, exactly as in rich.

`StyleLike` is either a concrete `Style` or a style *name/definition* string
(e.g. `"bold red"` or a theme name such as `"repr.number"`), resolved against
the console's theme at render time, like rich's `StyleType = Union[str, Style]`.
-/

namespace Rich

/-- Bit numbers of the style attributes, in rich's order. -/
inductive Attr where
  | bold | dim | italic | underline | blink | blink2 | reverse | conceal | strike
  | underline2 | frame | encircle | overline
  deriving BEq, Repr, Inhabited

namespace Attr
def bit : Attr → Nat
  | .bold => 0 | .dim => 1 | .italic => 2 | .underline => 3 | .blink => 4 | .blink2 => 5
  | .reverse => 6 | .conceal => 7 | .strike => 8 | .underline2 => 9 | .frame => 10
  | .encircle => 11 | .overline => 12
def all : Array Attr :=
  #[.bold, .dim, .italic, .underline, .blink, .blink2, .reverse, .conceal, .strike,
    .underline2, .frame, .encircle, .overline]
def name : Attr → String
  | .bold => "bold" | .dim => "dim" | .italic => "italic" | .underline => "underline"
  | .blink => "blink" | .blink2 => "blink2" | .reverse => "reverse" | .conceal => "conceal"
  | .strike => "strike" | .underline2 => "underline2" | .frame => "frame"
  | .encircle => "encircle" | .overline => "overline"
/-- SGR code for each attribute. -/
def sgr : Attr → String
  | .bold => "1" | .dim => "2" | .italic => "3" | .underline => "4" | .blink => "5"
  | .blink2 => "6" | .reverse => "7" | .conceal => "8" | .strike => "9" | .underline2 => "21"
  | .frame => "51" | .encircle => "52" | .overline => "53"
/-- Attribute names and aliases accepted in style definitions. -/
def ofName? : String → Option Attr
  | "dim" | "d" => some .dim | "bold" | "b" => some .bold | "italic" | "i" => some .italic
  | "underline" | "u" => some .underline | "blink" => some .blink | "blink2" => some .blink2
  | "reverse" | "r" => some .reverse | "conceal" | "c" => some .conceal
  | "strike" | "s" => some .strike | "underline2" | "uu" => some .underline2
  | "frame" => some .frame | "encircle" => some .encircle | "overline" | "o" => some .overline
  | _ => none
end Attr

/-- A terminal style (rich `Style`). -/
structure Style where
  color : Option Color := none
  bgcolor : Option Color := none
  /-- Attribute values (bit per `Attr`), meaningful only where `setAttributes` has the bit. -/
  attributes : Nat := 0
  /-- Which attributes are set (others are unset and inherit). -/
  setAttributes : Nat := 0
  link : Option String := none
  linkId : String := ""
  /-- Opaque metadata (rich uses this for Textual event handlers). -/
  metaData : Option String := none
  deriving Repr, Inhabited

/-- Powers of two for the attribute bits. -/
def attrBits : Array Nat := #[1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192]

/-- `2^i` for attribute bit `i < 14`. A table lookup: the runtime's `Nat.shiftLeft` goes
through GMP even for small values. -/
@[inline] def attrBit (i : Nat) : Nat := attrBits[i]!

namespace Style

instance : BEq Style where
  beq a b := a.color == b.color && a.bgcolor == b.bgcolor && a.attributes == b.attributes &&
    a.setAttributes == b.setAttributes && a.link == b.link && a.metaData == b.metaData

instance : Hashable Style where
  hash s := mixHash (hash s.color) (mixHash (hash s.bgcolor) (mixHash (hash s.attributes)
    (mixHash (hash s.setAttributes) (mixHash (hash s.link) (hash s.metaData)))))

/-- The null style, which changes nothing. -/
def null : Style := {}

/-- Is this the null style? (rich: `not style`) -/
def isNull (s : Style) : Bool :=
  s.setAttributes == 0 && s.color.isNone && s.bgcolor.isNone && s.link.isNone && s.metaData.isNone

private def makeLinkId (link : Option String) : String :=
  match link with
  | some l => toString (hash l % 100000000)
  | none => ""

/-- Build a style from optional attribute flags and colors (rich `Style(...)`). -/
def new (color : Option Color := none) (bgcolor : Option Color := none)
    (bold dim italic underline blink blink2 reverse conceal strike underline2 frame encircle overline :
      Option Bool := none)
    (link : Option String := none) : Style := Id.run do
  let flags := #[bold, dim, italic, underline, blink, blink2, reverse, conceal, strike,
    underline2, frame, encircle, overline]
  let mut attrs := 0
  let mut set := 0
  for i in [0:flags.size] do
    match flags[i]! with
    | some v => set := set ||| attrBit i; if v then attrs := attrs ||| attrBit i
    | none => pure ()
  return { color, bgcolor, attributes := attrs, setAttributes := set, link, linkId := makeLinkId link }

/-- Style with only colors set (rich `Style.from_color`). -/
def fromColor (color : Option Color := none) (bgcolor : Option Color := none) : Style := { color, bgcolor }

/-- Get an attribute: `some true/false` if set, `none` if unset. -/
def get (s : Style) (a : Attr) : Option Bool :=
  let b := attrBit a.bit
  if s.setAttributes &&& b != 0 then some (s.attributes &&& b != 0) else none

/-- Is the attribute set to true? -/
@[inline] def has (s : Style) (a : Attr) : Bool := s.get a == some true

/-- Set an attribute to a value. -/
def set (s : Style) (a : Attr) (v : Bool) : Style :=
  let b := attrBit a.bit
  { s with setAttributes := s.setAttributes ||| b,
           attributes := if v then s.attributes ||| b else s.attributes &&& (8191 ^^^ b) }

def bold (s : Style) := s.get .bold
def dim (s : Style) := s.get .dim
def italic (s : Style) := s.get .italic
def underline (s : Style) := s.get .underline
def blink (s : Style) := s.get .blink
def blink2 (s : Style) := s.get .blink2
def reverse (s : Style) := s.get .reverse
def conceal (s : Style) := s.get .conceal
def strike (s : Style) := s.get .strike
def underline2 (s : Style) := s.get .underline2
def frame (s : Style) := s.get .frame
def encircle (s : Style) := s.get .encircle
def overline (s : Style) := s.get .overline

/-- Style definition string, e.g. `"bold red on white"` (rich `str(style)`). -/
protected def toString (s : Style) : String := Id.run do
  let mut parts : Array String := #[]
  for a in Attr.all do
    match s.get a with
    | some true => parts := parts.push a.name
    | some false => parts := parts.push ("not " ++ a.name)
    | none => pure ()
  if let some c := s.color then parts := parts.push c.name
  if let some c := s.bgcolor then parts := parts.push "on" |>.push c.name
  if let some l := s.link then
    if !l.isEmpty then parts := parts.push "link" |>.push l
  let r := " ".intercalate parts.toList
  return if r.isEmpty then "none" else r

instance : ToString Style := ⟨Style.toString⟩

/-- Parse a style definition such as `"bold red on #00ff00"` or `"not italic link https://…"`
(rich `Style.parse`). -/
def parse? (definition : String) : Except String Style := do
  if strip definition == "none" || definition.isEmpty then return null
  let mut words := splitWhitespace definition
  let mut color : Option Color := none
  let mut bgcolor : Option Color := none
  let mut link : Option String := none
  let mut style : Style := {}
  while true do
    match words with
    | [] => break
    | original :: rest =>
      words := rest
      let word := original.toLower
      if word == "on" then
        match words with
        | [] => throw "color expected after 'on'"
        | w :: rest' =>
          words := rest'
          match Color.parse? w with
          | .ok c => bgcolor := some c
          | .error e => throw s!"unable to parse '{w}' as background color; {e}"
      else if word == "not" then
        match words with
        | [] => throw "expected style attribute after 'not', found ''"
        | w :: rest' =>
          words := rest'
          match Attr.ofName? w with
          | some a => style := style.set a false
          | none => throw s!"expected style attribute after 'not', found '{w}'"
      else if word == "link" then
        match words with
        | [] => throw "URL expected after 'link'"
        | w :: rest' => words := rest'; link := some w
      else match Attr.ofName? word with
        | some a => style := style.set a true
        | none =>
          match Color.parse? word with
          | .ok c => color := some c
          | .error e => throw s!"unable to parse '{word}' as color; {e}"
  return { style with color, bgcolor, link, linkId := makeLinkId link }

/-- Parse a style definition, panicking on error. -/
def parse! (s : String) : Style :=
  match parse? s with
  | .ok st => st
  | .error e => panic! e

/-- Normalize a style definition (rich `Style.normalize`). -/
def normalize (s : String) : String :=
  match parse? s with
  | .ok st => st.toString
  | .error _ => (strip s).toLower

/-- Combine two styles: settings in `b` override those in `a` (rich `a + b`). -/
def combine (a b : Style) : Style :=
  if b.isNull then a
  else if a.isNull then b
  else
    { color := b.color <|> a.color
      bgcolor := b.bgcolor <|> a.bgcolor
      attributes := (a.attributes &&& (8191 ^^^ b.setAttributes)) ||| (b.attributes &&& b.setAttributes)
      setAttributes := a.setAttributes ||| b.setAttributes
      link := b.link <|> a.link
      linkId := if b.linkId.isEmpty then a.linkId else b.linkId
      metaData := match a.metaData, b.metaData with
        | some x, some y => some (x ++ y)
        | x, y => y <|> x }

instance : Append Style := ⟨combine⟩

/-- Combine an optional style with another (rich `Style + Optional[Style]`). -/
def addOpt (a : Style) (b : Option Style) : Style :=
  match b with | some b => a ++ b | none => a

/-- Combine a list of styles (rich `Style.combine` / `Style.chain`). -/
def chain (styles : List Style) : Style := styles.foldl (· ++ ·) null

/-- True if the background is unset or the default color. -/
def transparentBackground (s : Style) : Bool := s.bgcolor.isNone || (s.bgcolor.map Color.isDefault).getD false

/-- A style with only this style's background color. -/
def backgroundStyle (s : Style) : Style := { bgcolor := s.bgcolor }

/-- This style without colors. -/
def withoutColor (s : Style) : Style :=
  if s.isNull then null else { s with color := none, bgcolor := none, metaData := none }

/-- This style without links or metadata. -/
def clearMetaAndLinks (s : Style) : Style :=
  if s.isNull then null else { s with link := none, linkId := "", metaData := none }

/-- Replace the link. -/
def updateLink (s : Style) (link : Option String) : Style :=
  { s with link, linkId := makeLinkId link }

/-- SGR parameter string for this style in a color system (rich `_make_ansi_codes`). -/
def ansiCodes (s : Style) (colorSystem : ColorSystem) : String := Id.run do
  let mut sgr : Array String := #[]
  let attrs := s.attributes &&& s.setAttributes
  if attrs != 0 then
    for a in Attr.all do
      if attrs &&& attrBit a.bit != 0 then sgr := sgr.push a.sgr
  if let some c := s.color then
    sgr := sgr ++ (c.downgrade colorSystem).getAnsiCodes.toArray
  if let some c := s.bgcolor then
    sgr := sgr ++ ((c.downgrade colorSystem).getAnsiCodes false).toArray
  return ";".intercalate sgr.toList

/-- Render `text` wrapped in this style's escape codes (rich `Style.render`). -/
def render (s : Style) (text : String) (colorSystem : Option ColorSystem := some .truecolor)
    (legacyWindows := false) : String :=
  match colorSystem with
  | none => text
  | some cs =>
    if text.isEmpty then text else
    let attrs := s.ansiCodes cs
    let rendered := if attrs.isEmpty then text else "\x1b[" ++ attrs ++ "m" ++ text ++ "\x1b[0m"
    match s.link with
    | some l =>
      if !l.isEmpty && !legacyWindows then
        "\x1b]8;id=" ++ s.linkId ++ ";" ++ l ++ "\x1b\\" ++ rendered ++ "\x1b]8;;\x1b\\"
      else rendered
    | none => rendered

/-- CSS for this style (rich `Style.get_html_style`). -/
def getHtmlStyle (s : Style) (theme : TerminalTheme := TerminalTheme.DEFAULT) : String := Id.run do
  let mut css : Array String := #[]
  let mut color := s.color
  let mut bgcolor := s.bgcolor
  if s.has .reverse then
    let t := color
    color := bgcolor
    bgcolor := t
  if s.has .dim then
    let fg := match color with
      | none => theme.foregroundColor
      | some c => c.getTruecolor theme
    color := some (Color.fromTriplet (blendRgb fg theme.backgroundColor 0.5))
  if let some c := color then
    let t := c.getTruecolor theme
    css := css.push s!"color: {t.hex}" |>.push s!"text-decoration-color: {t.hex}"
  if let some c := bgcolor then
    let t := c.getTruecolor theme false
    css := css.push s!"background-color: {t.hex}"
  if s.has .bold then css := css.push "font-weight: bold"
  if s.has .italic then css := css.push "font-style: italic"
  if s.has .underline then css := css.push "text-decoration: underline"
  if s.has .strike then css := css.push "text-decoration: line-through"
  if s.has .overline then css := css.push "text-decoration: overline"
  return "; ".intercalate css.toList

end Style

/-- A style or a style name/definition resolved at render time (rich `StyleType`). -/
inductive StyleLike where
  | style (s : Style)
  | name (s : String)
  deriving BEq, Repr, Inhabited

namespace StyleLike
/-- The empty style name `""`. -/
def none : StyleLike := .name ""
/-- Falsy in rich's sense: `""` or the null style. -/
def isEmpty : StyleLike → Bool
  | .style s => s.isNull
  | .name s => s.isEmpty
instance : Coe Style StyleLike := ⟨.style⟩
instance : Coe String StyleLike := ⟨.name⟩
instance : OfNat StyleLike 0 := ⟨.none⟩
protected def toString : StyleLike → String
  | .style s => s.toString
  | .name s => s
instance : ToString StyleLike := ⟨StyleLike.toString⟩
end StyleLike

/-- A stack of styles, each combined with the one below (rich `StyleStack`). -/
structure StyleStack where
  stack : Array Style
  deriving Inhabited

namespace StyleStack
def new (default : Style) : StyleStack := ⟨#[default]⟩
def current (s : StyleStack) : Style := s.stack.back!
def push (s : StyleStack) (st : Style) : StyleStack := ⟨s.stack.push (s.current ++ st)⟩
def pop (s : StyleStack) : StyleStack := if s.stack.size > 1 then ⟨s.stack.pop⟩ else s
end StyleStack

end Rich
