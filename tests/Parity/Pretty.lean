import tests.Harness
import Rich.Pretty
import Rich.PyNumber
import Rich.ReprDerive

namespace Tests.Parity.Pretty
open Rich

/-! Mirrors tests/gen/pretty.py. -/

def fl (s : String) : PyValue := .float (PyNumber.parseFloat? s).get!
def d (kvs : List (String × PyValue)) : PyValue := .dict (kvs.toArray.map fun (k, v) => (.str k, v))
def point (x y : Int) : PyValue := .dataclass "Point" #[("x", .int x), ("y", .int y)]
def pair (a b : PyValue) : PyValue := .namedtuple "Pair" #[("first", a), ("second", b)]
def bird (name : String) (eats : List String) (fly := true) (extinct := false) (ratio : PyValue := .int 1) : PyValue :=
  .richRepr "Bird" #[.arg name, .key "eats" eats, .keyDefault "fly" fly true,
    .keyDefault "extinct" extinct false, .kwDefault "ratio" ratio (.int 1)]
def egg (size : Nat) (colour := "white") : PyValue :=
  .richRepr "Egg" #[.arg size, .keyDefault "colour" colour "white"] (angular := true)
def bare : PyValue := .richRepr "Bare" #[]
def bareAngular : PyValue := .richRepr "BareAngular" #[] (angular := true)
def emptyDc : PyValue := .dataclass "Empty" #[]
def nothing : PyValue := .namedtuple "Nothing" #[]
def config (name : String) (values : List Nat) (nested : PyValue) : PyValue :=
  .dataclass "Config" #[("name", .str name), ("values", toPretty values), ("nested", nested)]
def custom (r : String) : PyValue := .raw r "__main__.Custom"
def bytes (xs : List Nat) : PyValue := .bytes ⟨xs.toArray.map (·.toUInt8)⟩
def range (n : Nat) : List Nat := List.range n

def SCALARS : List PyValue := [
  .none, .bool true, .bool false, .int 0, .int (-5), .int (2 ^ 200), .int (-(2 ^ 70)), fl "1.5",
  .float PyNumber.inf, .float (-PyNumber.inf), .float PyNumber.nan, .float (Float.ofBits 0x8000000000000000),
  fl "1e16", fl "1e15", .float (0.1 + 0.2), fl "1e-7", fl "123456789.123", fl "5e-324",
  fl "1.7976931348623157e308",
  .str "hello", .str "it's", .str "say \"hi\"", .str "both ' and \"", .str "tab\tnew\nline\\",
  .str "\x00\x1b\x7f\u0085​", .str "café 中文 😀", .str "", bytes [], .bytes "bytes".toUTF8,
  bytes [0, 39, 34, 127, 255, 92], .bytes "it's".toUTF8]

def NESTED : PyValue := d [
  ("name", .str "rich"),
  ("version", toPretty ((15, 0, 0) : Nat × Nat × Nat)),
  ("tags", toPretty ["terminal", "ansi", "color"]),
  ("flags", d [("debug", .bool false), ("verbose", .bool true), ("level", .none)]),
  ("matrix", toPretty [[1, 2, 3], [4, 5, 6], [7, 8, 9]]),
  ("point", point 1 2),
  ("pair", pair (.str "a") (toPretty [1, 2])),
  ("empty", .list #[.list #[], .tuple #[], .dict #[], .set #[], .frozenset #[]])]

def p (c : Console) (obj : PyValue) (indentSize : Nat := 4) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := some false) (indentGuides := false)
    (maxLength maxString maxDepth : Option Nat := none) (expandAll := false) (margin : Nat := 0)
    (insertLine := false) (highlighter : Option Highlighter := none) : IO Unit :=
  c.print (Pretty.new obj highlighter indentSize justify overflow noWrap indentGuides maxLength maxString
    maxDepth expandAll margin insertLine)

def deep : PyValue := d [
  ("a", .list #[.int 1, .list #[.int 2, .list #[.int 3, .list #[.int 4,
      d [("b", .tuple #[.int 5, .tuple #[.int 6]])]]]]]),
  ("e", .list #[]), ("s", .set #[]), ("f", .frozenset #[]), ("pt", point 1 2), ("pair", pair (.int 1) (.int 2)),
  ("bird", bird "x" []), ("egg", egg 3), ("bare", bare), ("nothing", nothing), ("empty", emptyDc)]

def thing (a b c : PyValue) : PyValue := .attrs "Thing" #[("a", a), ("b", b), ("c", c)]

/-! Types with derived `ToPretty` instances (`pretty_derived`). -/

structure Point where
  x : Int
  y : Int
deriving ToPretty

structure Point3 extends Point where
  z : Float
deriving ToPretty

structure Box (α : Type) where
  items : List α
  label : String
deriving ToPretty

inductive Shape where
  | circle (center : Point) (radius : Float)
  | poly : List Point → Shape
  | group (children : List Shape)
  | nested : Shape → Shape
  | empty
deriving ToPretty

inductive Tree (α : Type) where
  | leaf
  | node (l : Tree α) (v : α) (r : Tree α)
deriving ToPretty

structure AutoBird where
  name : String
  eats : List String
  fly : Bool := true
  wings : Nat := 4
deriving RichReprAuto

structure AutoEgg where
  size : Nat
  colour : String := "white"
deriving RichReprAngular

def cases : Array Case := #[
  { name := "pretty_scalars", run := fun c => do for x in SCALARS do p c x },
  { name := "pretty_nested_80", width := 80, run := fun c => p c NESTED },
  { name := "pretty_nested_40", width := 40, run := fun c => p c NESTED },
  { name := "pretty_nested_20", width := 20, run := fun c => p c NESTED },
  { name := "pretty_nested_8", width := 8, run := fun c => p c NESTED },
  { name := "pretty_max_length", width := 60, run := fun c => do
      p c (toPretty (range 20)) (maxLength := some 5)
      p c (.dict ((range 10).toArray.map fun (i : Nat) => (.int i, .str (toString i)))) (maxLength := some 3)
      p c (.list #[toPretty (range 10), toPretty ((1, 2, 3, 4) : Nat × Nat × Nat × Nat)]) (maxLength := some 2)
      p c (.tuple #[.int 1]) (maxLength := some 0)
      p c (toPretty [1, 2]) (maxLength := some 0)
      p c (d [("a", .int 1)]) (maxLength := some 0)
      p c (.set ((range 6).toArray.map fun (i : Nat) => .int i)) (maxLength := some 4)
      p c NESTED (maxLength := some 2) },
  { name := "pretty_max_string", width := 50, run := fun c => do
      p c (.str "abcdefghijklmnopqrstuvwxyz") (maxString := some 10)
      p c (.list #[.str "short", .str "a much longer string here", .bytes "bytes are long too".toUTF8]) (maxString := some 5)
      p c (d [("keykeykey", .str "valuevalue"), ("k", .str "v")]) (maxString := some 3)
      p c (.str "中文中文中文中文") (maxString := some 3)
      p c (.str "exact") (maxString := some 5) },
  { name := "pretty_max_depth", width := 60, run := fun c => do
      for dd in [0:5] do p c deep (maxDepth := some dd) },
  { name := "pretty_indent_guides", width := 30, run := fun c => do
      p c NESTED (indentGuides := true)
      p c NESTED (indentGuides := true) (indentSize := 2) },
  { name := "pretty_expand_all", width := 80, run := fun c => do
      p c (d [("a", toPretty [1, 2]), ("b", .tuple #[.int 3]), ("c", .dict #[]), ("d", point 1 2)]) (expandAll := true)
      p c (.list #[.int 1, .list #[.int 2, .list #[.int 3]]]) (expandAll := true) (indentSize := 2) },
  { name := "pretty_objects", width := 50, run := fun c => do
      p c (point 10 20)
      p c (config "cfg" [1, 2, 3] (d [("x", point 1 2)]))
      p c (pair (.str "one") (point 3 4))
      p c (bird "gull" ["fish", "chips", "ice cream", "sausage rolls"] (fly := false) (ratio := fl "1.0"))
      p c (bird "penguin" ["fish"] (fly := false) (extinct := false) (ratio := .int 2))
      p c (egg 5)
      p c (egg 5 "speckled brown and blue")
      p c (.list ((List.range 4).toArray.map fun i => egg i "blue"))
      p c (.list #[bare, bareAngular, emptyDc, nothing])
      p c (d [("nested", .list #[bird "a" [], egg 1])]) (indentGuides := true) },
  { name := "pretty_objects_narrow", width := 20, run := fun c => do
      p c (config "cfg" [1, 2, 3] (d [("x", point 1 2)]))
      p c (egg 5 "speckled brown and blue")
      p c (bird "gull" ["fish", "chips"])
      p c (pair (.str "one") (point 3 4)) },
  { name := "pretty_attrs", width := 40, run := fun c => do
      p c (thing (.int 1) (toPretty [1, 2]) (.raw "<5>"))
      p c (thing (.str "a long string value") (d [("k", toPretty [1, 2, 3, 4, 5])]) (.raw "<zz>"))
      p c (.list #[.attrs "NoFields" #[], thing (.int 1) (.int 2) (.raw "<4>")]) (maxDepth := some 1) },
  { name := "pretty_tuples", width := 12, run := fun c => do
      p c (.tuple #[.int 1])
      p c (.tuple #[.tuple #[.int 1]])
      p c (.tuple #[toPretty [1, 2, 3, 4, 5]])
      p c (.tuple #[.tuple #[.str "abcdefghijk"]])
      p c (.tuple #[])
      p c (toPretty ((1, 2) : Nat × Nat))
      p c (.list ((List.range 3).toArray.map fun (i : Nat) => .tuple #[.int i])) },
  { name := "pretty_keys", width := 40, run := fun c => do
      p c (.dict #[(.int 1, .str "int"), (fl "2.5", .str "float"), (.none, .str "none"), (.bool false, .str "negzero"),
                   (toPretty ((1, 2) : Nat × Nat), .str "tuple"), (.bytes "k".toUTF8, .str "bytes"), (.str "s", .str "str")])
      p c (.dict #[(.tuple #[.int 1, .tuple #[.str "a", fl "2.5"]], toPretty (List.range' 1 10))]) },
  { name := "pretty_containers", width := 40, run := fun c => do
      p c (PyValue.deque #[.int 1, .int 2, .int 3])
      p c (PyValue.deque #[.int 1, .int 2] (some 5))
      p c (PyValue.deque #[])
      p c (PyValue.deque #[] (some 2))
      p c (PyValue.counter #[(.str "a", .int 3), (.str "b", .int 1)])
      p c (PyValue.counter #[])
      p c (PyValue.defaultdict "<class 'list'>" #[(.str "x", toPretty [1, 2])])
      p c (PyValue.defaultdict "<class 'int'>" #[])
      p c (PyValue.array "i" #[.int 1, .int 2, .int 3])
      p c (PyValue.array "d" #[])
      p c (PyValue.deque #[.str "a long string", .str "another long string", .str "third"] (some 3))
      p c (.set #[.int 1, .int 2, .int 3])
      p c (.frozenset #[.int 1, .int 2, .int 3]) },
  { name := "pretty_wide", width := 16, run := fun c => do
      p c (toPretty ["中文中文", "日本語", "한국어", "😀😀😀"])
      p c (d [("键", .str "值值值值值值")]) },
  { name := "pretty_custom_repr", width := 40, run := fun c => do
      p c (.list #[custom "<custom>", custom "multi\nline", custom "a\rb"])
      p c (custom "\x1b[1;31mred bold\x1b[0m plain \x1b[38;5;45mfg\x1b[48;2;10;20;30m bg")
      p c (custom "")
      p c (.list #[.int (10 ^ 4300), .int 7]) },
  { name := "pretty_options", width := 40, run := fun c => do
      p c (d [("a", .int 1), ("b", toPretty [1, 2, 3])]) (justify := some .center)
      p c (d [("a", .int 1), ("b", toPretty [1, 2, 3])]) (justify := some .right)
      p c (.str ("".pushn 'x' 60)) (overflow := some .ellipsis) (noWrap := some true)
      p c (.str ("".pushn 'x' 60)) (overflow := some .crop)
      p c (.str ("".pushn 'x' 60))
      p c (toPretty ["abc", "def", "ghi", "jkl", "mno"]) (margin := 20)
      p c (toPretty [1, 2, 3]) (insertLine := true)
      p c (toPretty (range 20)) (insertLine := true)
      p c (d [("a", toPretty [1, 2, 3])]) (highlighter := some NullHighlighter)
      p c (toPretty [1, 2, 3]) (indentGuides := true) },
  { name := "pretty_measure", width := 40, run := fun c => do
      for obj in [toPretty [1, 2, 3], NESTED, .str "", .str ("".pushn 'x' 50), d [("a", .str "中文")]] do
        let m := c.measure (Pretty.new obj) (some c.options)
        c.print (Text.new s!"{m.minimum} {m.maximum}") },
  { name := "pretty_repr_fn", width := 80, run := fun c => do
      c.print (Text.new (prettyRepr NESTED))
      c.print (Text.new (prettyRepr NESTED (maxWidth := 30)))
      c.print (Text.new (prettyRepr NESTED (maxWidth := 30) (indentSize := 2)))
      c.print (Text.new (prettyRepr NESTED (maxLength := some 1) (maxString := some 2) (maxDepth := some 2)))
      c.print (Text.new (prettyRepr [1, 2, 3] (expandAll := true)))
      c.print (Text.new (prettyRepr (d [("k", .str "v")]) (maxWidth := 0)))
      c.print (Text.new (prettyRepr (PyValue.list #[.int 1, .list #[.int 2]]) (maxWidth := -5)))
      c.print (Text.new (bird "gull" ["fish"] (fly := false)).repr)
      c.print (Text.new (egg 3 "red").repr)
      c.print (Text.new bareAngular.repr) },
  { name := "pretty_pprint", width := 40, run := fun c => do
      pprint NESTED (console := some c)
      pprint NESTED (console := some c) (indentGuides := false) (maxLength := some 2)
      pprint (range 30) (console := some c) (expandAll := true) (maxLength := some 3)
      pprint ("".pushn 'x' 70) (console := some c) (maxString := some 50) },
  { name := "pretty_derived", width := 40, run := fun c => do
      c.print (Pretty.new [Shape.circle ⟨0, 0⟩ 1.5, .poly [⟨1, 2⟩], .empty, .group [.empty, .nested .empty]])
      c.print (Pretty.new ({ x := 1, y := 2, z := 3.0 } : Point3))
      c.print (Pretty.new (Box.mk [1, 2, 3] "nums"))
      c.print (Pretty.new (Tree.node .leaf 1 (.node .leaf 2 .leaf)))
      let pts : List Point := (List.range 3).map fun (i : Nat) => ⟨i, -(i : Int)⟩
      c.print (Pretty.new (PyValue.dict #[(.str "origin", toPretty (Point.mk 0 0)), (.str "pts", toPretty pts)])
        (maxDepth := some 2)) },
  { name := "pretty_derived_auto", width := 40, run := fun c => do
      c.print (Pretty.new ({ name := "gull", eats := ["fish"] } : AutoBird))
      c.print (Pretty.new ({ name := "gull", eats := ["fish", "chips", "ice cream"], fly := false, wings := 2 } : AutoBird))
      c.print (Pretty.new [({ size := 3 } : AutoEgg), { size := 4, colour := "blue" }])
      c.print (Text.new (reprOf ({ name := "gull", eats := ["fish"], wings := 2 } : AutoBird)))
      c.print (Text.new (reprOf ({ size := 4, colour := "blue" } : AutoEgg))) },
  { name := "pretty_lean_types", width := 40, run := fun c => do
      c.print (Pretty.new ([none, some 'a'] : List (Option Char)))
      c.print (Pretty.new ((1, "two", 3.5, true) : Nat × String × Float × Bool))
      c.print (Pretty.new (((), (#[1, 2] : Array Int))))
      c.print (Pretty.new "xy".toUTF8)
      c.print (Pretty.new (Std.HashMap.ofList [("k", 1)] : Std.HashMap String Nat))
      c.print (Pretty.new (((1, 2), 3) : (Nat × Nat) × Nat))
      c.print (Pretty.new ((-3 : Int), (7 : UInt8), (2 : Fin 5)))
      c.print (Pretty.new [[(1, "a")], [(2, "b"), (3, "c")]] (maxLength := some 1)) },
  { name := "pretty_print_highlight", width := 40, highlight := true, run := fun c => do
      c.print (Pretty.new (PyValue.list #[.int 1, .str "two", fl "3.0", .none, .bool true]))
      c.print (Pretty.new (d [("url", .str "https://example.com"), ("ip", .str "192.168.0.1")])) }
]

end Tests.Parity.Pretty
