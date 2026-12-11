import Rich.Panel
import Rich.Table
import Rich.Pretty
import Rich.Containers
import Rich.Highlighter
import Rich.Pygments.Lexer

/-!
# Inspect (rich `_inspect.py` and `rich.inspect`)

`Inspect` renders a report on an object: its signature (if callable), documentation, value,
and attributes (values, and methods with their signatures and docs), in a panel.

Lean has no Python objects to introspect, so the object is described by an `InspectObject`: the
title Python would derive from it, what kind of object it is, its value, its docstring and its
attributes (what `dir()` and `getattr` would give). Objects described the same way render
exactly as in Python.

```lean
def point : InspectObject := .ofInstance "__main__.Point" (value := .dataclass "Point" #[("x", .int 1), ("y", .int 2)])
  (doc := some "A point in 2D space.")
  (attributes := #[("x", .value (.int 1)), ("y", .value (.int 2)),
    ("norm", .callable { signature := .sig "()", doc := some "Distance from the origin." })])

#eval do Rich.inspect point (methods := true)
```

* `InspectObject.attributes` is `dir(obj)`: it is sorted by name, as `dir()` does. To match
  Python with `dunder := true` or `all := true`, list the dunder attributes too.
* `doc` is the raw `__doc__`; it is cleaned like `inspect.getdoc` (and again by rich).
* `InspectObject.ofValue` describes a plain value with no attributes (Python would also list
  the methods of its type).
-/

namespace Rich

/-- The result of `inspect.signature(obj)`. -/
inductive InspectSignature where
  /-- `str(inspect.signature(obj))`, e.g. `(x, y=1) -> int`. -/
  | sig (s : String)
  /-- `signature()` raises `ValueError` (no signature found): shown as `(...)`. -/
  | unknown
  /-- `signature()` raises `TypeError` (not supported): no signature is shown. -/
  | unsupported
  deriving Inhabited, BEq

/-- What kind of callable (the prefix of its signature). -/
inductive CallableKind where
  /-- `def` -/
  | function
  /-- `async def` (a coroutine function) -/
  | asyncFunction
  /-- `class` -/
  | class_
  deriving Inhabited, BEq

/-- A callable object (function, method, class, …). -/
structure InspectCallable where
  signature : InspectSignature := .sig "()"
  kind : CallableKind := .function
  /-- The raw docstring (`__doc__`, or what `inspect.getdoc` finds). -/
  doc : Option String := none
  /-- `repr(obj)`, shown when there is no signature. -/
  repr : String := "<function>"
  /-- `__qualname__`: shown in the signature of the inspected object itself. -/
  qualname : String := ""
  deriving Inhabited

/-- An attribute of an inspected object (`getattr(obj, name)`). -/
inductive InspectAttr where
  /-- A non-callable value. -/
  | value (v : PyValue)
  /-- A callable value. -/
  | callable (c : InspectCallable)
  /-- `getattr` raised an exception; `repr` is its `repr()`, e.g. `AttributeError('boom')`. -/
  | error (repr : String)
  deriving Inhabited

/-- A description of an object to inspect. -/
structure InspectObject where
  /-- `str(obj)` for classes, callables and modules, `str(type(obj))` otherwise (e.g.
  `<class '__main__.Point'>`): the default title. -/
  title : String
  /-- The object is callable (a class, a function, or an instance with `__call__`). -/
  callable : Option InspectCallable := none
  /-- The object is a module. -/
  isModule : Bool := false
  /-- The value (shown in a panel unless the object is a class, a callable or a module). -/
  value : Option PyValue := none
  /-- The raw docstring (`__doc__`). -/
  doc : Option String := none
  /-- The attributes (`dir(obj)` with `getattr`). -/
  attributes : Array (String × InspectAttr) := #[]
  deriving Inhabited

namespace InspectObject

/-- `inspect.isclass(obj)`. -/
def isClass (o : InspectObject) : Bool :=
  match o.callable with
  | some c => c.kind == .class_
  | none => false

/-- An instance of class `cls` (qualified name, e.g. `__main__.Point`). -/
def ofInstance (cls : String) (value : PyValue) (doc : Option String := none)
    (attributes : Array (String × InspectAttr) := #[]) : InspectObject :=
  { title := s!"<class '{cls}'>", value := some value, doc, attributes }

/-- A class (qualified name `cls`); `signature` is that of its constructor. -/
def ofClass (cls : String) (signature : InspectSignature := .sig "()") (doc : Option String := none)
    (attributes : Array (String × InspectAttr) := #[]) (qualname : Option String := none) : InspectObject :=
  let qualname := qualname.getD (((cls.splitOn ".").getLast?).getD cls)
  { title := s!"<class '{cls}'>", doc, attributes,
    callable := some { signature, kind := .class_, doc, repr := s!"<class '{cls}'>", qualname } }

/-- A function; `title` is its `str()` (e.g. `<function f at 0x…>`). -/
def ofFunction (qualname : String) (signature : InspectSignature) (title : String) (doc : Option String := none)
    (isAsync := false) (attributes : Array (String × InspectAttr) := #[]) : InspectObject :=
  { title, doc, attributes,
    callable := some { signature, kind := if isAsync then .asyncFunction else .function, doc, repr := title, qualname } }

/-- A module. -/
def ofModule (name : String) (file : Option String := none) (doc : Option String := none)
    (attributes : Array (String × InspectAttr) := #[]) : InspectObject :=
  let title := match file with
    | some f => s!"<module '{name}' from '{f}'>"
    | none => s!"<module '{name}' (built-in)>"
  { title, isModule := true, doc, attributes }

/-- A plain value of a builtin type, with no attributes. -/
def ofValue [ToPretty α] (x : α) (doc : Option String := none) : InspectObject :=
  let v := toPretty x
  { title := s!"<class '{v.typeName}'>", value := some v, doc }

end InspectObject

namespace Inspect

/-- Python `inspect.cleandoc`. -/
def cleandoc (doc : String) : String := Id.run do
  let mut lines := ((Pygments.expandTabs doc 8).splitOn "\n").toArray
  let mut margin : Option Nat := none
  for line in lines.extract 1 lines.size do
    let content := (line.toList.dropWhile (· == ' ')).length
    if content > 0 then
      let indent := line.length - content
      margin := some (match margin with | some m => min m indent | none => indent)
  if !lines.isEmpty then
    lines := lines.set! 0 (String.ofList (lines[0]!.toList.dropWhile (· == ' ')))
  if let some m := margin then
    for i in [1:lines.size] do
      lines := lines.set! i (Rich.sliceFrom lines[i]! m)
  while !lines.isEmpty && lines.back!.isEmpty do lines := lines.pop
  while !lines.isEmpty && lines[0]!.isEmpty do lines := lines.extract 1 lines.size
  return "\n".intercalate lines.toList

/-- rich `escape_control_codes`. -/
def escapeControlCodes (s : String) : String :=
  if !s.any (fun c => c == '\x07' || c == '\x08' || c == '\x0b' || c == '\x0c' || c == '\r') then s else
  String.join <| s.toList.map fun c => match c with
    | '\x07' => "\\a" | '\x08' => "\\b" | '\x0b' => "\\v" | '\x0c' => "\\f" | '\r' => "\\r"
    | c => c.toString

/-- rich `_first_paragraph`. -/
def firstParagraph (doc : String) : String := (doc.splitOn "\n\n").headD doc

end Inspect

/-- A renderable report on an object (rich `Inspect`). Note `all` defaults to `true` here, as
in rich's class; `Rich.inspect` defaults it to `false`. -/
structure Inspect where
  obj : InspectObject
  title : Option TextType := none
  help : Bool := false
  methods : Bool := false
  docs : Bool := true
  /-- rich `private` (a Lean keyword). -/
  private_ : Bool := false
  dunder : Bool := false
  sort : Bool := true
  all : Bool := true
  value : Bool := true
  deriving Inhabited

namespace Inspect

/-- rich `Inspect(obj, title=…, help=…, …)`. -/
def new (obj : InspectObject) (title : Option TextType := none) (help := false) (methods := false) (docs := true)
    (private_ := false) (dunder := false) (sort := true) (all := true) (value := true) : Inspect :=
  { obj, title, help, methods, docs, private_, dunder, sort, all, value }

private def hl : Highlighter := ReprHighlighter

/-- The effective options, as rich's constructor resolves them. -/
private def showMethods (i : Inspect) : Bool := i.all || i.methods
private def showDunder (i : Inspect) : Bool := i.all || i.dunder
private def showPrivate (i : Inspect) : Bool := i.all || i.private_ || i.dunder
private def showDocs (i : Inspect) : Bool := i.docs || i.help

/-- rich `_make_title` / the `title` attribute. -/
def titleText (i : Inspect) : TextType :=
  match i.title with
  | some t => if t.isEmpty then .text (hl.applyStr i.obj.title) else t
  | none => .text (hl.applyStr i.obj.title)

/-- rich `_get_formatted_doc`. -/
def formattedDoc (i : Inspect) (doc : Option String) : Option String := do
  let d ← doc
  -- `inspect.getdoc` cleans the docstring, then rich cleans it again
  let d := Rich.strip (cleandoc (cleandoc d))
  let d := if i.help then d else firstParagraph d
  return escapeControlCodes d

/-- rich `_get_signature`. -/
def getSignature (name : String) (c : InspectCallable) : Option Text := do
  let sig ← match c.signature with
    | .sig s => some (s ++ ":")
    | .unknown => some "(...)"
    | .unsupported => none
  let qualname := if name.isEmpty then c.qualname else name
  let prefix_ := match c.kind with
    | .class_ => "class"
    | .asyncFunction => "async def"
    | .function => "def"
  return Text.assemble [.styled (prefix_ ++ " ") (.name ("inspect." ++ prefix_.replace " " "_")),
    .styled qualname "inspect.callable", .text (hl.applyStr sig)]

private def cell (r : Renderable) : Option Cell := some ⟨r, none⟩

private def isCallableAttr : InspectAttr → Bool
  | .callable _ => true
  | _ => false

private def stripUnderscores (s : String) : String :=
  String.ofList ((s.toList.dropWhile (· == '_')).reverse.dropWhile (· == '_')).reverse

/-- rich `Inspect._render`. -/
def renderItems (i : Inspect) : Array Renderable := Id.run do
  let obj := i.obj
  -- `dir()` is sorted
  let keyed := obj.attributes.mapIdx fun k a => (k, a)
  let all := (keyed.qsort fun (ka, (a, _)) (kb, (b, _)) => if a != b then a < b else ka < kb).map (·.2)
  let total := all.size
  let mut items := all
  if !i.showDunder then items := items.filter fun (k, _) => !k.startsWith "__"
  if !i.showPrivate then items := items.filter fun (k, _) => !k.startsWith "_"
  let notShown := total - items.size
  if i.sort then
    let key (x : String × InspectAttr) : Bool × String := (isCallableAttr x.2, (stripUnderscores x.1).toLower)
    let indexed := items.mapIdx fun k x => (k, x)
    items := (indexed.qsort fun (ka, a) (kb, b) =>
      let (ca, sa) := key a
      let (cb, sb) := key b
      if ca != cb then (!ca && cb) else if sa != sb then sa < sb else ka < kb).map (·.2)
  let mut table := (Table.grid (padding := ((0, 1) : Nat × Nat)) (expand := false)).addColumn (justify := .right)
  let mut out : Array Renderable := #[]
  if let some c := obj.callable then
    if let some s := getSignature "" c then
      out := out.push (.text s) |>.push (.str "")
  if i.showDocs then
    if let some d := i.formattedDoc obj.doc then
      out := out.push (.text (hl.apply (Text.new d (style := "inspect.help")))) |>.push (.str "")
  if i.value && !(obj.isClass || obj.callable.isSome || obj.isModule) then
    if let some v := obj.value then
      let pretty := Pretty.new v (indentGuides := true) (maxLength := some 10) (maxString := some 60)
      out := out.push (Panel.new pretty (borderStyle := "inspect.value.border")).toRenderable |>.push (.str "")
  for (key, attr) in items do
    let keyText := Text.assemble [.styled key (if key.startsWith "__" then "inspect.attr.dunder" else "inspect.attr"),
      .styled " =" "inspect.equals"]
    match attr with
    | .error r =>
      table := table.addRow [cell (.text (keyText.stylize "inspect.error")), cell (.text (hl.applyStr r))]
    | .callable c =>
      if !i.showMethods then continue
      match getSignature key c with
      | none =>
        let p := Pretty.new (PyValue.raw c.repr) (highlighter := some hl)
        table := table.addRow [cell (.text keyText), cell p.toRenderable]
      | some sigText =>
        let mut sigText := sigText
        if i.showDocs then
          if let some docs := i.formattedDoc c.doc then
            sigText := sigText.appendStr (if docs.any (· == '\n') then "\n" else " ")
            sigText := sigText.appendText ((hl.applyStr docs).stylize "inspect.doc")
        table := table.addRow [cell (.text keyText), cell (.text sigText)]
    | .value v =>
      let p := Pretty.new v (highlighter := some hl)
      table := table.addRow [cell (.text keyText), cell p.toRenderable]
  if table.rowCount > 0 then out := out.push table.toRenderable
  else if notShown > 0 then
    out := out.push (.text (Text.fromMarkup
      s!"[b cyan]{notShown}[/][i] attribute(s) not shown.[/i] Run [b][magenta]inspect[/]([not b]inspect[/])[/b] for options."))
  return out

/-- rich `Inspect.__rich__`: the report in a panel. -/
def toPanel (i : Inspect) : Panel :=
  Panel.fit (Group.new i.renderItems.toList) (title := some i.titleText) (borderStyle := "scope.border")
    (padding := ((0, 1) : Nat × Nat))

def toRenderable (i : Inspect) : Renderable := i.toPanel.toRenderable
instance : ToRenderable Inspect := ⟨toRenderable⟩
instance : Coe Inspect Renderable := ⟨toRenderable⟩

end Inspect

/-- Inspect an object (rich `inspect`): print a report on it to `console` (default: the global
console). `all` shows methods, private and dunder attributes. -/
def inspect (obj : InspectObject) (console : Option Console := none) (title : Option TextType := none)
    (help := false) (methods := false) (docs := true) (private_ := false) (dunder := false) (sort := true)
    (all := false) (value := true) : IO Unit := do
  let c ← match console with
    | some c => pure c
    | none => getConsole
  c.print (Inspect.new obj title help methods docs private_ dunder sort all value)

end Rich
