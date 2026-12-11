import Std.Data.HashMap
import Std.Data.HashSet
import Rich.PyFloat
import Rich.PyRepr

/-!
# Python values and `repr` (rich `repr.py`)

Lean has no Python objects, so the pretty printer (`Rich.Pretty`) works on `PyValue`, a model
of the values rich pretty-prints: `None`, bools, arbitrary-precision ints, floats, `str`,
`bytes`, lists, tuples, sets, frozensets, dicts, namedtuples, dataclasses, attrs classes,
objects with `__rich_repr__` (`@rich.repr.auto`), other containers with custom braces
(`deque`, `Counter`, `defaultdict`, …) and objects with an arbitrary custom `repr`.

* `PyValue.repr?` is Python's `repr()` of the value (exact, including `str`/`bytes`/`float`
  escaping and rich's `auto_repr` for `__rich_repr__` objects).
* `ToPretty α` converts Lean values: `Nat`/`Int` → int, `Float` → float, `String`/`Char` → str,
  `Bool`, `Option` (→ `None`), `List`/`Array` → list, products → tuples (right-nested
  products are flattened, so `(1, 2, 3)` is a 3-tuple), `Unit` → `()`, `ByteArray` → bytes,
  `Std.HashMap` → dict, `Std.HashSet` → set.
* Describe your own structures with `PyValue.dataclass`, `PyValue.richRepr` (`__rich_repr__`)
  or `PyValue.attrs`, or derive the instance with `deriving ToPretty`
  (`import Rich.ReprDerive`).

```lean
structure Point where
  x : Int
  y : Int

instance : ToPretty Point where
  toPretty p := .dataclass "Point" #[("x", toPretty p.x), ("y", toPretty p.y)]

-- `@rich.repr.auto` style: positional arg, keyword arg, keyword arg hidden when equal to default
structure Bird where
  name : String
  eats : List String
  fly : Bool := true

instance : ToPretty Bird where
  toPretty b := .richRepr "Bird" #[.arg b.name, .key "eats" b.eats, .keyDefault "fly" b.fly true]
```

Differences from Python, by necessity:

* Sets, frozensets and `Std.HashSet`/`Std.HashMap` print in the order of the given array
  (for hash containers, their iteration order). CPython orders sets by hash; to reproduce a
  CPython set exactly, list its elements in CPython's iteration order (e.g. small
  non-negative ints in a small set iterate in ascending order).
* Values are trees, so there are no reference cycles; rich prints a cycle as `...`, which you
  can model with `PyValue.raw "..."`.
* `RichArg.keyDefault` hides the argument when the value equals the default using
  `PyValue.pyEq`, a model of Python `==` (numeric `1 == 1.0 == True`, tuples equal to
  namedtuples, sets/dicts unordered).
* Integers with more than 4300 digits fail to `repr`, as in CPython 3.14 (rich then shows a
  `<repr-error …>`).
-/

namespace Rich

mutual
/-- A Python value, as seen by rich's pretty printer. -/
inductive PyValue where
  | none
  | bool (b : Bool)
  | int (i : Int)
  | float (f : Float)
  | str (s : String)
  | bytes (b : ByteArray)
  | list (items : Array PyValue)
  | tuple (items : Array PyValue)
  | set (items : Array PyValue)
  | frozenset (items : Array PyValue)
  | dict (items : Array (PyValue × PyValue))
  /-- `collections.namedtuple` instance with the default repr. -/
  | namedtuple (name : String) (fields : Array (String × PyValue))
  /-- `@dataclass` instance with the generated repr (only fields with `repr=True`). -/
  | dataclass (name : String) (fields : Array (String × PyValue))
  /-- `@attr.s`/`@define` instance (only fields with `repr=True`). -/
  | attrs (name : String) (fields : Array (String × PyValue))
  /-- Object with `__rich_repr__` (and `@rich.repr.auto`'s `__repr__`); `angular` gives the
  `<Name …>` form. -/
  | richRepr (name : String) (args : Array RichArg) (angular : Bool := false)
  /-- A sequence container with its own braces, e.g. `deque([` `])` `deque()`. -/
  | sequence (openBrace closeBrace empty : String) (items : Array PyValue)
  /-- A mapping container with its own braces, e.g. `Counter({` `})` `Counter()`. -/
  | mapping (openBrace closeBrace empty : String) (items : Array (PyValue × PyValue))
  /-- An object whose `repr()` is `repr`, of class `cls` (used in rich's message for an empty
  repr). -/
  | raw (repr : String) (cls : String := "object")

/-- One item of a `__rich_repr__` result. -/
inductive RichArg where
  /-- `yield value` (positional). -/
  | pos (v : PyValue)
  /-- `yield key, value`. -/
  | kw (key : String) (v : PyValue)
  /-- `yield key, value, default`: omitted when `value == default`. -/
  | kwDefault (key : String) (v : PyValue) (default : PyValue)
end

instance : Inhabited PyValue := ⟨.none⟩
instance : Inhabited RichArg := ⟨.pos .none⟩

/-- Raised when a `__rich_repr__` can't be generated (rich `ReprError`). -/
structure ReprError where
  message : String
  deriving Repr, Inhabited

/-- Conversion of Lean values to Python-like values for pretty printing. -/
class ToPretty (α : Type u) where
  toPretty : α → PyValue

/-- Marker class for `deriving RichReprAuto` (needs `import Rich.ReprDerive`), which derives a
`ToPretty` instance printing a structure like a class decorated with `@rich.repr.auto`. -/
class RichReprAuto (α : Type u) : Prop

/-- Marker class for `deriving RichReprAngular`: like `RichReprAuto` with the angular
`<Name …>` form (`@rich.repr.auto(angular=True)`). -/
class RichReprAngular (α : Type u) : Prop

export ToPretty (toPretty)

namespace PyValue

/-- `collections.deque` (`maxlen` as in Python). -/
def deque (items : Array PyValue) (maxlen : Option Nat := Option.none) : PyValue :=
  match maxlen with
  | Option.none => .sequence "deque([" "])" "deque()" items
  | some m => .sequence "deque([" s!"], maxlen={m})" s!"deque(maxlen={m})" items

/-- `collections.Counter` (items in iteration order). -/
def counter (items : Array (PyValue × PyValue)) : PyValue := .mapping "Counter({" "})" "Counter()" items

/-- `collections.defaultdict`; `factoryRepr` is the repr of the default factory, e.g.
`"<class 'list'>"`. -/
def defaultdict (factoryRepr : String) (items : Array (PyValue × PyValue)) : PyValue :=
  .mapping s!"defaultdict({factoryRepr}, \{" "})" s!"defaultdict({factoryRepr}, \{})" items

/-- `types.MappingProxyType`. -/
def mappingproxy (items : Array (PyValue × PyValue)) : PyValue :=
  .mapping "mappingproxy({" "})" "mappingproxy({})" items

/-- `array.array` with a type code such as `"i"` or `"d"`. -/
def array (typecode : String) (items : Array PyValue) : PyValue :=
  let tc := PyRepr.pyStrRepr typecode
  .sequence s!"array({tc}, [" "])" s!"array({tc})" items

/-- Python `bytes.__repr__`. -/
def bytesRepr (b : ByteArray) : String := Id.run do
  let hasSingle := b.data.any (· == 39)
  let hasDouble := b.data.any (· == 34)
  let quote : UInt8 := if hasSingle && !hasDouble then 34 else 39
  let mut out := "b".push (Char.ofNat quote.toNat)
  for c in b.data do
    if c == quote || c == 92 then out := (out.push '\\').push (Char.ofNat c.toNat)
    else if c == 9 then out := out ++ "\\t"
    else if c == 10 then out := out ++ "\\n"
    else if c == 13 then out := out ++ "\\r"
    else if c < 32 || c ≥ 127 then out := out ++ "\\x" ++ PyRepr.hexDigits c.toNat 2
    else out := out.push (Char.ofNat c.toNat)
  return out.push (Char.ofNat quote.toNat)

/-- CPython's message when converting an int with too many digits to a string. -/
def intLimitMessage : String :=
  "Exceeds the limit (4300 digits) for integer string conversion; use sys.set_int_max_str_digits() to increase the limit"

/-- Python `int.__repr__` (fails beyond 4300 digits, as CPython 3.14 does by default). -/
def intRepr? (i : Int) : Except String String :=
  let s := toString i.natAbs
  if s.length > 4300 then .error intLimitMessage
  else .ok (if i < 0 then "-" ++ s else s)

/-- Numeric view of bools, ints and floats for Python `==`. -/
private inductive Num where
  | int (i : Int)
  | float (f : Float)

private def num? : PyValue → Option Num
  | .bool b => some (.int (if b then 1 else 0))
  | .int i => some (.int i)
  | .float f => some (.float f)
  | _ => Option.none

/-- Exact comparison of a float with an int (Python `1.0 == 1`). -/
private def floatEqInt (f : Float) (i : Int) : Bool :=
  match PyFloat.classify f with
  | .zero _ => i == 0
  | .finite b =>
    let sgnOk := b.neg == (i < 0)
    if !sgnOk then false
    else if b.e ≥ 0 then b.m * 2 ^ b.e.toNat == i.natAbs
    else
      let d := 2 ^ (-b.e).toNat
      b.m % d == 0 && b.m / d == i.natAbs
  | _ => false

private def numEq : Num → Num → Bool
  | .int a, .int b => a == b
  | .float a, .float b => a == b
  | .float a, .int b => floatEqInt a b
  | .int a, .float b => floatEqInt b a

/-- Tuple view (tuples and namedtuples compare as tuples in Python). -/
private def tupleItems? : PyValue → Option (Array PyValue)
  | .tuple xs => some xs
  | .namedtuple _ fs => some (fs.map (·.2))
  | _ => Option.none

private def setItems? : PyValue → Option (Array PyValue)
  | .set xs => some xs
  | .frozenset xs => some xs
  | _ => Option.none

/-- A model of Python `==` (used for `__rich_repr__` defaults). -/
partial def pyEq (a b : PyValue) : Bool :=
  match num? a, num? b with
  | some x, some y => numEq x y
  | _, _ =>
    let arrEq (xs ys : Array PyValue) : Bool :=
      xs.size == ys.size && (xs.zip ys).all fun (x, y) => pyEq x y
    let fieldsEq (xs ys : Array (String × PyValue)) : Bool :=
      xs.size == ys.size && (xs.zip ys).all fun (x, y) => x.1 == y.1 && pyEq x.2 y.2
    let dictEq (xs ys : Array (PyValue × PyValue)) : Bool :=
      xs.size == ys.size && xs.all fun (k, v) =>
        match ys.find? (fun (k', _) => pyEq k k') with
        | some (_, v') => pyEq v v'
        | Option.none => false
    match tupleItems? a, tupleItems? b with
    | some xs, some ys => arrEq xs ys
    | _, _ =>
    match setItems? a, setItems? b with
    | some xs, some ys => xs.size == ys.size && xs.all fun x => ys.any (pyEq x ·)
    | _, _ =>
    match a, b with
    | .none, .none => true
    | .str x, .str y => x == y
    | .bytes x, .bytes y => x.data == y.data
    | .list xs, .list ys => arrEq xs ys
    | .dict xs, .dict ys => dictEq xs ys
    | .mapping o1 c1 _ xs, .mapping o2 c2 _ ys => o1 == o2 && c1 == c2 && dictEq xs ys
    | .mapping _ _ _ xs, .dict ys => dictEq xs ys
    | .dict xs, .mapping _ _ _ ys => dictEq xs ys
    | .sequence o1 c1 _ xs, .sequence o2 c2 _ ys => o1 == o2 && c1 == c2 && arrEq xs ys
    | .dataclass n1 f1, .dataclass n2 f2 => n1 == n2 && fieldsEq f1 f2
    | .attrs n1 f1, .attrs n2 f2 => n1 == n2 && fieldsEq f1 f2
    | .richRepr n1 a1 g1, .richRepr n2 a2 g2 =>
      n1 == n2 && g1 == g2 && a1.size == a2.size && (a1.zip a2).all fun
        | (.pos x, .pos y) => pyEq x y
        | (.kw k x, .kw k' y) => k == k' && pyEq x y
        | (.kwDefault k x d, .kwDefault k' y d') => k == k' && pyEq x y && pyEq d d'
        | _ => false
    | .raw r1 c1, .raw r2 c2 => r1 == r2 && c1 == c2
    | _, _ => false

mutual
/-- Python `repr()` appended to `out`. Fails like CPython for ints over 4300 digits. -/
partial def reprInto (v : PyValue) (out : String) : Except String String := do
  match v with
  | .none => return out ++ "None"
  | .bool b => return out ++ PyRepr.pyBoolRepr b
  | .int i => return out ++ (← intRepr? i)
  | .float f => return out ++ PyFloat.pyRepr f
  | .str s => return out ++ PyRepr.pyStrRepr s
  | .bytes b => return out ++ bytesRepr b
  | .list xs => seqInto "[" "]" "[]" xs out
  | .tuple xs =>
    if xs.size == 1 then return (← reprInto xs[0]! (out ++ "(")) ++ ",)"
    else seqInto "(" ")" "()" xs out
  | .set xs => seqInto "{" "}" "set()" xs out
  | .frozenset xs => seqInto "frozenset({" "})" "frozenset()" xs out
  | .dict kvs => mapInto "{" "}" "{}" kvs out
  | .sequence o c e xs => seqInto o c e xs out
  | .mapping o c e kvs => mapInto o c e kvs out
  | .namedtuple n fs | .dataclass n fs | .attrs n fs =>
    let mut out := out ++ n ++ "("
    let mut first := true
    for (k, x) in fs do
      if !first then out := out ++ ", "
      first := false
      out ← reprInto x (out ++ k ++ "=")
    return out ++ ")"
  | .richRepr n args angular =>
    -- rich `auto_repr`
    let mut parts : Array String := #[]
    for a in args do
      match a with
      | .pos x => parts := parts.push (← reprInto x "")
      | .kw k x => parts := parts.push (← reprInto x (k ++ "="))
      | .kwDefault k x d =>
        if pyEq d x then continue
        parts := parts.push (← reprInto x (k ++ "="))
    if angular then return out ++ "<" ++ n ++ " " ++ " ".intercalate parts.toList ++ ">"
    else return out ++ n ++ "(" ++ ", ".intercalate parts.toList ++ ")"
  | .raw r _ => return out ++ r

partial def seqInto (o c e : String) (xs : Array PyValue) (out : String) : Except String String := do
  if xs.isEmpty then return out ++ e
  let mut out := out ++ o
  let mut first := true
  for x in xs do
    if !first then out := out ++ ", "
    first := false
    out ← reprInto x out
  return out ++ c

partial def mapInto (o c e : String) (kvs : Array (PyValue × PyValue)) (out : String) :
    Except String String := do
  if kvs.isEmpty then return out ++ e
  let mut out := out ++ o
  let mut first := true
  for (k, x) in kvs do
    if !first then out := out ++ ", "
    first := false
    out ← reprInto k out
    out ← reprInto x (out ++ ": ")
  return out ++ c
end

/-- Python `repr(value)`; an error message where Python would raise. -/
def repr? (v : PyValue) : Except String String := reprInto v ""

/-- Python `repr(value)`, or rich's `<repr-error '…'>` if it fails. -/
def repr (v : PyValue) : String :=
  match v.repr? with
  | .ok s => s
  | .error e => "<repr-error " ++ PyRepr.pyStrRepr e ++ ">"

/-- Python `type(value).__name__`. -/
def typeName : PyValue → String
  | .none => "NoneType"
  | .bool _ => "bool"
  | .int _ => "int"
  | .float _ => "float"
  | .str _ => "str"
  | .bytes _ => "bytes"
  | .list _ => "list"
  | .tuple _ => "tuple"
  | .set _ => "set"
  | .frozenset _ => "frozenset"
  | .dict _ => "dict"
  | .namedtuple n _ | .dataclass n _ | .attrs n _ | .richRepr n _ _ => n
  | .sequence o _ _ _ | .mapping o _ _ _ => (o.splitOn "(").headD o
  | .raw _ cls => (cls.splitOn ".").getLastD cls

/-- Is the value a container or object that the pretty printer can expand over several lines?
(rich `pretty.is_expandable`) -/
def isExpandable : PyValue → Bool
  | .list _ | .tuple _ | .set _ | .frozenset _ | .dict _ | .namedtuple _ _ | .dataclass _ _
  | .attrs _ _ | .richRepr _ _ _ | .sequence _ _ _ _ | .mapping _ _ _ _ => true
  | _ => false

/-- Python `repr(type(value))`, e.g. `<class 'int'>`. -/
def typeRepr (v : PyValue) : String :=
  match v with
  | .raw _ cls => s!"<class '{cls}'>"
  | .namedtuple n _ | .dataclass n _ | .attrs n _ | .richRepr n _ _ => s!"<class '__main__.{n}'>"
  | _ => s!"<class '{v.typeName}'>"

instance : ToString PyValue := ⟨PyValue.repr⟩

end PyValue

namespace RichArg
/-- A positional argument (`yield value`). -/
def arg [ToPretty α] (x : α) : RichArg := .pos (toPretty x)
/-- A keyword argument (`yield key, value`). -/
def key [ToPretty α] (k : String) (x : α) : RichArg := .kw k (toPretty x)
/-- A keyword argument hidden when equal to its default (`yield key, value, default`). -/
def keyDefault [ToPretty α] (k : String) (x d : α) : RichArg := .kwDefault k (toPretty x) (toPretty d)
instance : Coe PyValue RichArg := ⟨.pos⟩
end RichArg

/-- A `(name, value)` field for `PyValue.dataclass`/`attrs`/`namedtuple`. -/
def pyField [ToPretty α] (name : String) (x : α) : String × PyValue := (name, toPretty x)

/-! ## Instances -/

instance : ToPretty PyValue := ⟨id⟩
instance : ToPretty Bool := ⟨.bool⟩
instance : ToPretty Nat := ⟨fun n => .int n⟩
instance : ToPretty Int := ⟨.int⟩
instance : ToPretty UInt8 := ⟨fun n => .int n.toNat⟩
instance : ToPretty UInt16 := ⟨fun n => .int n.toNat⟩
instance : ToPretty UInt32 := ⟨fun n => .int n.toNat⟩
instance : ToPretty UInt64 := ⟨fun n => .int n.toNat⟩
instance : ToPretty USize := ⟨fun n => .int n.toNat⟩
instance : ToPretty (Fin n) := ⟨fun i => .int i.val⟩
instance : ToPretty Float := ⟨.float⟩
instance : ToPretty Float32 := ⟨fun f => .float f.toFloat⟩
instance : ToPretty String := ⟨.str⟩
instance : ToPretty Char := ⟨fun c => .str c.toString⟩
instance : ToPretty Unit := ⟨fun _ => .tuple #[]⟩
instance : ToPretty ByteArray := ⟨.bytes⟩
instance [ToPretty α] : ToPretty (Option α) := ⟨fun | none => .none | some a => toPretty a⟩
instance [ToPretty α] : ToPretty (List α) := ⟨fun xs => .list (xs.toArray.map toPretty)⟩
instance [ToPretty α] : ToPretty (Array α) := ⟨fun xs => .list (xs.map toPretty)⟩

/-- Items of a right-nested product, flattened into one tuple. -/
class ToPrettyTuple (α : Type u) where
  tupleItems : α → Array PyValue

instance (priority := low) [ToPretty α] : ToPrettyTuple α := ⟨fun a => #[toPretty a]⟩
instance [ToPretty α] [ToPrettyTuple β] : ToPrettyTuple (α × β) :=
  ⟨fun (a, b) => #[toPretty a] ++ ToPrettyTuple.tupleItems b⟩
instance [ToPretty α] [ToPrettyTuple β] : ToPretty (α × β) :=
  ⟨fun (a, b) => .tuple (#[toPretty a] ++ ToPrettyTuple.tupleItems b)⟩

instance [BEq α] [Hashable α] [ToPretty α] [ToPretty β] : ToPretty (Std.HashMap α β) :=
  ⟨fun m => .dict (m.toArray.map fun (k, v) => (toPretty k, toPretty v))⟩
instance [BEq α] [Hashable α] [ToPretty α] : ToPretty (Std.HashSet α) :=
  ⟨fun s => .set (s.toArray.map toPretty)⟩

/-- Python `repr()` of a Lean value via its `ToPretty` instance. -/
def reprOf [ToPretty α] (x : α) : String := (toPretty x).repr

end Rich
