import Rich.PyFloat
import Rich.PyRepr

/-!
# Python numbers, field values and `str.format` (support for `Rich.Progress`)

rich's progress columns take Python format strings such as
`"[progress.description]{task.description}"` or `"{task.percentage:>3.0f}%"`, evaluated with
`text_format.format(task=task)`. This module provides what is needed to do the same in Lean:

* `PyNum`: a Python `int` or `float`. rich keeps whatever the caller passed (`total=100` is an
  `int`, the default `100.0` a `float`) and `str()` differs (`100` vs `100.0`), so the task
  counters use this type, with Python's arithmetic (int op int = int, otherwise float).
  Numeric literals coerce: `(3 : PyNum)` is an int, `(2.5 : PyNum)` a float.
* `FieldValue`: a value of a task's `fields` dict (`None`, bool, int, float, str, dict), with
  Python's `str()` / `repr()` / `ascii()`.
* `PyFormat.formatValue v spec`: Python `format(v, spec)` (the format-spec mini language:
  fill, align, sign, `z`, `#`, `0`, width, `,`/`_` grouping, precision and the types
  `s d n b o x X c e E f F g G %`), exact for floats thanks to `Rich.PyFloat`.
* `PyFormat.compile` / `PyFormat.render`: Python `str.format` (literal text, `{{`/`}}`, fields
  `{arg.attr[key]!conv:spec}` with nested replacement fields in the spec).

Unsupported: the `#` alternate form for `g`/`G`, 3.14's fractional-part grouping, and locale
specific `n` formatting (treated like `d` / `g`).
-/

namespace Rich

/-! ### Exact int ↔ float conversions -/

/-- Python `int(x)` for a finite float: truncation toward zero, exact. (`nan`/`inf` give 0;
Python raises.) -/
def pyIntOfFloat (x : Float) : Int :=
  match PyFloat.classify x with
  | .finite b =>
    let mag : Nat := if b.e ≥ 0 then b.m <<< b.e.toNat else b.m >>> (-b.e).toNat
    if b.neg then -(mag : Int) else mag
  | _ => 0

/-- Python `math.ceil(x)` for a finite float. -/
def pyCeil (x : Float) : Int := pyIntOfFloat x.ceil

/-- The double nearest to `num / den` (round half to even), as Python's true division of two
ints. `den > 0`. -/
def ratToFloat (neg : Bool) (num den : Nat) : Float :=
  if num == 0 || den == 0 then (if neg then -0.0 else 0.0)
  else if num < 2 ^ 53 && den < 2 ^ 53 then
    let f := num.toFloat / den.toFloat
    if neg then -f else f
  else
    let nb : Int := Nat.log2 num + 1
    let db : Int := Nat.log2 den + 1
    -- scale so that the quotient has 55 or 56 bits
    let shift : Int := 55 - (nb - db)
    let (n', d') := if shift ≥ 0 then (num <<< shift.toNat, den) else (num, den <<< (-shift).toNat)
    let q := n' / d'
    let r := n' % d'
    let extra := Nat.log2 q + 1 - 53
    let mant := q >>> extra
    let rem := q % (2 ^ extra)
    let half := 2 ^ (extra - 1)
    let up := rem > half || (rem == half && (r != 0 || mant % 2 == 1))
    let mant := if up then mant + 1 else mant
    let f := Float.scaleB mant.toFloat ((extra : Int) - shift)
    if neg then -f else f

/-- Python `float(i)` (correctly rounded). -/
def intToFloat (i : Int) : Float :=
  if i.natAbs < 2 ^ 53 then Float.ofInt i else ratToFloat (i < 0) i.natAbs 1

/-- Python `max(a, b)` for floats (keeps `a` unless `b > a`). -/
def pyMaxF (a b : Float) : Float := if b > a then b else a
/-- Python `min(a, b)` for floats (keeps `a` unless `b < a`). -/
def pyMinF (a b : Float) : Float := if b < a then b else a

/-! ### Python numbers -/

/-- A Python number: an `int` or a `float`. -/
inductive PyNum where
  | int (i : Int)
  | float (f : Float)
  deriving Inhabited

namespace PyNum

/-- Python `float(x)`. -/
def toFloat : PyNum → Float
  | .int i => intToFloat i
  | .float f => f

instance : OfNat PyNum n := ⟨.int n⟩
instance : OfScientific PyNum := ⟨fun m s e => .float (OfScientific.ofScientific m s e)⟩
instance : Coe Float PyNum := ⟨.float⟩
instance : Coe Int PyNum := ⟨.int⟩
instance : Coe Nat PyNum := ⟨fun n => .int n⟩

protected def add : PyNum → PyNum → PyNum
  | .int a, .int b => .int (a + b)
  | a, b => .float (a.toFloat + b.toFloat)
protected def sub : PyNum → PyNum → PyNum
  | .int a, .int b => .int (a - b)
  | a, b => .float (a.toFloat - b.toFloat)
protected def mul : PyNum → PyNum → PyNum
  | .int a, .int b => .int (a * b)
  | a, b => .float (a.toFloat * b.toFloat)
protected def neg : PyNum → PyNum
  | .int a => .int (-a)
  | .float f => .float (-f)
instance : Add PyNum := ⟨PyNum.add⟩
instance : Sub PyNum := ⟨PyNum.sub⟩
instance : Mul PyNum := ⟨PyNum.mul⟩
instance : Neg PyNum := ⟨PyNum.neg⟩

/-- Python true division `a / b` (always a float; exact for two ints). -/
def div : PyNum → PyNum → Float
  | .int a, .int b =>
    if b == 0 then 0.0 / 0.0 else ratToFloat ((a < 0) != (b < 0)) a.natAbs b.natAbs
  | a, b => a.toFloat / b.toFloat

/-- Python `a < b`. -/
protected def lt : PyNum → PyNum → Bool
  | .int a, .int b => decide (a < b)
  | a, b => a.toFloat < b.toFloat
/-- Python `a <= b`. -/
protected def le : PyNum → PyNum → Bool
  | .int a, .int b => decide (a ≤ b)
  | a, b => a.toFloat ≤ b.toFloat
/-- Python `a == b` (numeric: `1 == 1.0`). -/
protected def beq : PyNum → PyNum → Bool
  | .int a, .int b => a == b
  | a, b => a.toFloat == b.toFloat
instance : BEq PyNum := ⟨PyNum.beq⟩

/-- Python `not x`. -/
def isZero : PyNum → Bool
  | .int a => a == 0
  | .float f => f == 0.0

/-- Python `int(x)`. -/
def toInt : PyNum → Int
  | .int a => a
  | .float f => pyIntOfFloat f

/-- Python `str(x)`. -/
def pyStr : PyNum → String
  | .int a => toString a
  | .float f => PyFloat.pyRepr f

instance : ToString PyNum := ⟨pyStr⟩
instance : Repr PyNum := ⟨fun n _ => n.pyStr⟩

/-- Python `max(0, x)`. -/
def max0 (x : PyNum) : PyNum := if x.lt (.int 0) then .int 0 else x

end PyNum

/-- Python `sum(xs)` (starting from the int `0`): ints are added exactly; from the first float
on, CPython ≥ 3.12 uses Neumaier compensated summation. -/
def pySum (xs : Array PyNum) (start : Nat := 0) : PyNum := Id.run do
  let mut acc : Int := 0
  let mut i := start
  while i < xs.size do
    match xs[i]! with
    | .int v => acc := acc + v; i := i + 1
    | .float _ => break
  if i ≥ xs.size then return .int acc
  let mut f : Float := intToFloat acc + xs[i]!.toFloat
  let mut c : Float := 0.0
  i := i + 1
  while i < xs.size do
    let x := xs[i]!.toFloat
    let t := f + x
    if f.abs ≥ x.abs then c := c + ((f - t) + x) else c := c + ((x - t) + f)
    f := t
    i := i + 1
  if c != 0.0 && !c.isNaN && !c.isInf then f := f + c
  return .float f

/-! ### Field values -/

/-- A value stored in a task's `fields` (Python `Any`, restricted to simple values). -/
inductive FieldValue where
  | none
  | bool (b : Bool)
  | int (i : Int)
  | float (f : Float)
  | str (s : String)
  | dict (entries : Array (String × FieldValue))
  deriving Inhabited

namespace FieldValue

instance : Coe String FieldValue := ⟨.str⟩
instance : Coe Bool FieldValue := ⟨.bool⟩
instance : Coe Int FieldValue := ⟨.int⟩
instance : Coe Nat FieldValue := ⟨fun n => .int n⟩
instance : Coe Float FieldValue := ⟨.float⟩
instance : OfNat FieldValue n := ⟨.int n⟩
instance : OfScientific FieldValue := ⟨fun m s e => .float (OfScientific.ofScientific m s e)⟩

/-- A number as a field value. -/
def ofNum : PyNum → FieldValue
  | .int i => .int i
  | .float f => .float f
instance : Coe PyNum FieldValue := ⟨ofNum⟩

/-- An optional float (`None` for `none`). -/
def ofOptFloat : Option Float → FieldValue
  | some f => .float f
  | Option.none => .none

/-- An optional number (`None` for `none`). -/
def ofOptNum : Option PyNum → FieldValue
  | some n => ofNum n
  | Option.none => .none

/-- Python `repr(v)`. -/
partial def pyRepr : FieldValue → String
  | .none => "None"
  | .bool b => PyRepr.pyBoolRepr b
  | .int i => toString i
  | .float f => PyFloat.pyRepr f
  | .str s => PyRepr.pyStrRepr s
  | .dict es =>
    "{" ++ ", ".intercalate (es.toList.map fun (k, v) => PyRepr.pyStrRepr k ++ ": " ++ pyRepr v) ++ "}"

/-- Python `str(v)`. -/
def pyStr : FieldValue → String
  | .str s => s
  | v => v.pyRepr

/-- Python `ascii(v)`: `repr` with non-ASCII characters escaped. -/
def pyAscii (v : FieldValue) : String := Id.run do
  let mut out := ""
  for c in v.pyRepr.toList do
    let n := c.toNat
    if n < 0x80 then out := out.push c
    else if n < 0x100 then out := out ++ "\\x" ++ PyRepr.hexDigits n 2
    else if n < 0x10000 then out := out ++ "\\u" ++ PyRepr.hexDigits n 4
    else out := out ++ "\\U" ++ PyRepr.hexDigits n 8
  return out

/-- Python type name (for error messages). -/
def typeName : FieldValue → String
  | .none => "NoneType" | .bool _ => "bool" | .int _ => "int" | .float _ => "float"
  | .str _ => "str" | .dict _ => "dict"

end FieldValue

/-! ### The format-spec mini language -/

namespace PyFormat

/-- A parsed format spec (`[[fill]align][sign]["z"]["#"]["0"][width][grouping]["." precision][type]`). -/
structure FormatSpec where
  fill : Option Char := none
  align : Option Char := none
  sign : Option Char := none
  noNegZero : Bool := false
  alternate : Bool := false
  /-- The `0` flag (only when no fill was given). -/
  zeroPad : Bool := false
  width : Option Nat := none
  grouping : Option Char := none
  precision : Option Nat := none
  type : Option Char := none
  deriving Inhabited

private def isAlignChar (c : Char) : Bool := c == '<' || c == '>' || c == '=' || c == '^'

/-- Parse a format spec; `typeName` is used in error messages. -/
def FormatSpec.parse (s : String) (typeName : String) : Except String FormatSpec := do
  let cs := s.toList.toArray
  let n := cs.size
  let mut i := 0
  let mut spec : FormatSpec := {}
  if n ≥ 2 && isAlignChar cs[1]! then
    spec := { spec with fill := some cs[0]!, align := some cs[1]! }
    i := 2
  else if n ≥ 1 && isAlignChar cs[0]! then
    spec := { spec with align := some cs[0]! }
    i := 1
  if i < n && (cs[i]! == '+' || cs[i]! == '-' || cs[i]! == ' ') then
    spec := { spec with sign := some cs[i]! }
    i := i + 1
  if i < n && cs[i]! == 'z' then
    spec := { spec with noNegZero := true }
    i := i + 1
  if i < n && cs[i]! == '#' then
    spec := { spec with alternate := true }
    i := i + 1
  if spec.fill.isNone && i < n && cs[i]! == '0' then
    spec := { spec with zeroPad := true }
    i := i + 1
  let mut w := 0
  let mut haveW := false
  while i < n && cs[i]!.isDigit do
    w := w * 10 + (cs[i]!.toNat - '0'.toNat)
    haveW := true
    i := i + 1
  if haveW then spec := { spec with width := some w }
  if i < n && (cs[i]! == ',' || cs[i]! == '_') then
    spec := { spec with grouping := some cs[i]! }
    i := i + 1
    if i < n && (cs[i]! == ',' || cs[i]! == '_') then
      if cs[i]! == cs[i - 1]! then throw s!"Cannot specify '{cs[i]!}' with '{cs[i]!}'."
      else throw "Cannot specify both ',' and '_'."
  if i < n && cs[i]! == '.' then
    i := i + 1
    let mut p := 0
    let mut haveP := false
    while i < n && cs[i]!.isDigit do
      p := p * 10 + (cs[i]!.toNat - '0'.toNat)
      haveP := true
      i := i + 1
    if !haveP then throw "Format specifier missing precision"
    spec := { spec with precision := some p }
  if n - i > 1 then throw s!"Invalid format specifier '{s}' for object of type '{typeName}'"
  if i < n then spec := { spec with type := some cs[i]! }
  return spec

private def repeatChar (c : Char) (n : Nat) : String := "".pushn c n

/-- Insert `sep` every `group` digits (from the right) of a digit string. -/
def groupDigits (ds : String) (sep : Char) (group : Nat := 3) : String := Id.run do
  let cs := ds.toList.toArray
  let n := cs.size
  let mut out := ""
  for i in [0:n] do
    if i > 0 && (n - i) % group == 0 then out := out.push sep
    out := out.push cs[i]!
  return out

/-- Lay out a formatted number: `sign`, `pfx` (`0x` …), the integer digits `ds` (grouped with
`grouping` every `group` digits) and the rest (`.5`, `e+05`, `%` …), padded per the spec. -/
private def layoutNumber (spec : FormatSpec) (sign pfx ds rest : String) (grouping : Option Char)
    (group : Nat) : String :=
  let fill := spec.fill.getD (if spec.zeroPad then '0' else ' ')
  let align := spec.align.getD (if spec.zeroPad then '=' else '>')
  let width := spec.width.getD 0
  let lead := sign ++ pfx
  -- sign-aware zero padding with grouping pads the digits themselves (CPython)
  let ds := Id.run do
    match grouping with
    | none => return ds
    | some sep =>
      if ds.isEmpty then return ds
      if align == '=' && fill == '0' then
        let minW := (width : Int) - lead.length - rest.length
        let mut digits := ds
        let mut g := groupDigits digits sep group
        while (g.length : Int) < minW do
          digits := "0" ++ digits
          g := groupDigits digits sep group
        return g
      else return groupDigits ds sep group
  let body := ds ++ rest
  let len := lead.length + body.length
  if width ≤ len then lead ++ body
  else
    let padN := width - len
    match align with
    | '<' => lead ++ body ++ repeatChar fill padN
    | '^' => repeatChar fill (padN / 2) ++ lead ++ body ++ repeatChar fill (padN - padN / 2)
    | '=' => lead ++ repeatChar fill padN ++ body
    | _ => repeatChar fill padN ++ lead ++ body

/-- Pad a string per the spec with default alignment `defaultAlign`. -/
private def padStr (spec : FormatSpec) (s : String) (defaultAlign : Char) : String :=
  let fill := spec.fill.getD (if spec.zeroPad then '0' else ' ')
  let align := spec.align.getD defaultAlign
  let width := spec.width.getD 0
  let len := s.length
  if width ≤ len then s
  else
    let padN := width - len
    match align with
    | '>' => repeatChar fill padN ++ s
    | '^' => repeatChar fill (padN / 2) ++ s ++ repeatChar fill (padN - padN / 2)
    | _ => s ++ repeatChar fill padN

/-- Python `format(s, spec)` for a `str`. -/
def formatStr (s : String) (spec : FormatSpec) : Except String String := do
  if spec.noNegZero then throw "Negative zero coercion (z) not allowed in format specifier"
  if spec.sign.isSome then throw "Sign not allowed in string format specifier"
  if spec.alternate then throw "Alternate form (#) not allowed in string format specifier"
  if let some g := spec.grouping then throw s!"Cannot specify '{g}' with 's'."
  if spec.align == some '=' then throw "'=' alignment not allowed in string format specifier"
  match spec.type with
  | none | some 's' => pure ()
  | some t => throw s!"Unknown format code '{t}' for object of type 'str'"
  let s := match spec.precision with
    | some p => String.ofList (s.toList.take p)
    | none => s
  return padStr spec s '<'

private def signStr (spec : FormatSpec) (neg : Bool) : String :=
  if neg then "-" else match spec.sign with
    | some '+' => "+"
    | some ' ' => " "
    | _ => ""

/-- Split a formatted magnitude into its leading digits and the rest. -/
private def splitDigits (s : String) : String × String :=
  let ds := s.toList.takeWhile Char.isDigit
  (String.ofList ds, String.ofList (s.toList.drop ds.length))

/-- CPython's `'g'`-style formatting with `Py_DTSF_ADD_DOT_0` (the float format with a
precision but no type): exponent notation when `exp < -4` or `exp ≥ p - 1`, otherwise fixed
with at least one digit after the point. `x` is finite and positive. -/
private def formatNoType (x : Float) (prec : Nat) : String :=
  let p := if prec == 0 then 1 else prec
  match PyFloat.classify x with
  | .nan => "nan"
  | .inf _ => "inf"
  | .zero _ => if p ≤ 1 then "0e+00" else "0.0"
  | .finite b =>
    let (d, q) := b.decimal
    let (hi, decpt) := PyFloat.roundSig d q p
    let ds := PyFloat.stripZerosRight (toString hi)
    let ds := if ds.isEmpty then "0" else ds
    if decpt ≤ -4 || decpt > (p : Int) - 1 then
      let mant := if ds.length == 1 then ds else (ds.take 1).toString ++ "." ++ (ds.drop 1).toString
      mant ++ "e" ++ PyFloat.expStr (decpt - 1)
    else
      let s := PyFloat.fixedOf ds decpt 0
      if s.contains '.' then s else s ++ ".0"

/-- Python `format(x, spec)` for a `float`. -/
def formatFloat (x : Float) (spec : FormatSpec) (typeName := "float") : Except String String := do
  let ty := spec.type
  match ty with
  | none | some 'e' | some 'E' | some 'f' | some 'F' | some 'g' | some 'G' | some 'n' | some '%' => pure ()
  | some t => throw s!"Unknown format code '{t}' for object of type '{typeName}'"
  if spec.grouping.isSome && ty == some 'n' then throw s!"Cannot specify '{spec.grouping.get!}' with 'n'."
  let isNan := x.isNaN
  let neg := !isNan && (x < 0 || (x == 0 && (1.0 / x) < 0))
  let ax := x.abs
  let prec := spec.precision
  let body : String := match ty with
    | some 'f' | some 'F' => PyFloat.formatF ax (prec.getD 6)
    | some 'e' | some 'E' => PyFloat.formatE ax (prec.getD 6)
    | some 'g' | some 'G' | some 'n' => PyFloat.formatG ax (prec.getD 6)
    | some '%' => PyFloat.formatF (ax * 100.0) (prec.getD 6) ++ "%"
    | _ => match prec with
      | none => PyFloat.pyRepr ax
      | some p => formatNoType ax p
  let body := if isNan then (if ty == some '%' then "nan%" else "nan") else body
  -- alternate form: always a decimal point
  let body := if spec.alternate && !body.contains '.' && !isNan && !x.isInf then
      match ty with
      | some 'f' | some 'F' => body ++ "."
      | some '%' => (body.dropEnd 1).toString ++ ".%"
      | some 'e' | some 'E' =>
        match body.splitOn "e" with
        | [m, e] => m ++ ".e" ++ e
        | _ => body
      | _ => body
    else body
  let body := match ty with
    | some 'F' | some 'E' | some 'G' => body.toUpper
    | _ => body
  let neg := if spec.noNegZero && neg && body.any Char.isDigit && body.all (fun c => !c.isDigit || c == '0') then false
    else neg
  let (ds, rest) := splitDigits body
  return layoutNumber spec (signStr spec neg) "" ds rest spec.grouping 3

private def digitsIn (n : Nat) (base : Nat) (upper : Bool) : String :=
  if base == 10 then toString n
  else
    let ds := Nat.toDigits base n
    let s := String.ofList ds
    if upper then s.toUpper else s

/-- Python `format(i, spec)` for an `int` (`typeName` for errors: `int` or `bool`). -/
def formatInt (i : Int) (spec : FormatSpec) (typeName := "int") : Except String String := do
  let isFloatType := match spec.type with
    | some 'e' | some 'E' | some 'f' | some 'F' | some 'g' | some 'G' | some '%' => true
    | _ => false
  if spec.noNegZero && !isFloatType then
    throw "Negative zero coercion (z) not allowed in integer format specifier"
  match spec.type with
  | some 'e' | some 'E' | some 'f' | some 'F' | some 'g' | some 'G' | some '%' =>
    formatFloat (intToFloat i) spec
  | some 'c' =>
    if spec.sign.isSome then throw "Sign not allowed with integer format specifier 'c'"
    if spec.alternate then throw "Alternate form (#) not allowed with integer format specifier 'c'"
    if spec.precision.isSome then throw "Precision not allowed in integer format specifier"
    if i < 0 || i > 0x10ffff then throw "%c arg not in range(0x110000)"
    return layoutNumber spec "" "" "" (Char.ofNat i.toNat).toString none 3
  | none | some 'd' | some 'n' | some 'b' | some 'o' | some 'x' | some 'X' =>
    if spec.precision.isSome then throw "Precision not allowed in integer format specifier"
    let ty := spec.type.getD 'd'
    if ty == 'n' && spec.grouping.isSome then throw s!"Cannot specify '{spec.grouping.get!}' with 'n'."
    let base := match ty with | 'b' => 2 | 'o' => 8 | 'x' | 'X' => 16 | _ => 10
    if base != 10 && spec.grouping == some ',' then throw s!"Cannot specify ',' with '{ty}'."
    let ds := digitsIn i.natAbs base (ty == 'X')
    let pfx := if spec.alternate then
        match ty with | 'b' => "0b" | 'o' => "0o" | 'x' => "0x" | 'X' => "0X" | _ => ""
      else ""
    return layoutNumber spec (signStr spec (i < 0)) pfx ds "" spec.grouping (if base == 10 then 3 else 4)
  | some t => throw s!"Unknown format code '{t}' for object of type '{typeName}'"

/-- Python `format(v, spec)`. -/
def formatValue (v : FieldValue) (specStr : String) : Except String String := do
  match v with
  | .str s => if specStr.isEmpty then return s else formatStr s (← FormatSpec.parse specStr "str")
  | .int i => if specStr.isEmpty then return toString i else formatInt i (← FormatSpec.parse specStr "int")
  | .float f =>
    if specStr.isEmpty then return PyFloat.pyRepr f else formatFloat f (← FormatSpec.parse specStr "float")
  | .bool b =>
    if specStr.isEmpty then return PyRepr.pyBoolRepr b
    else formatInt (if b then 1 else 0) (← FormatSpec.parse specStr "bool") "bool"
  | .none | .dict _ =>
    if specStr.isEmpty then return v.pyStr
    else throw s!"unsupported format string passed to {v.typeName}.__format__"

/-! ### `str.format` -/

/-- One step of a replacement field's name: `.attr` or `[key]`. -/
inductive FieldAccess where
  | attr (name : String)
  | index (key : String)
  deriving Inhabited, BEq, Repr

/-- A compiled format string: literal text and replacement fields. -/
inductive Piece where
  | lit (s : String)
  /-- `{arg.path!conv:spec}`; the spec may itself contain replacement fields. -/
  | field (arg : String) (path : Array FieldAccess) (conv : Option Char) (spec : Array Piece)
  deriving Inhabited

private def sliceChars (cs : Array Char) (a b : Nat) : String := String.ofList (cs.extract a b).toList

/-- Split a field name into the argument name and the attribute/index path
(CPython `formatter_field_name_split`). -/
def splitFieldName (name : String) : Except String (String × Array FieldAccess) := do
  let cs := name.toList.toArray
  let n := cs.size
  let mut i := 0
  while i < n && cs[i]! != '.' && cs[i]! != '[' do i := i + 1
  let arg := sliceChars cs 0 i
  let mut path : Array FieldAccess := #[]
  while i < n do
    if cs[i]! == '.' then
      let start := i + 1
      i := start
      while i < n && cs[i]! != '.' && cs[i]! != '[' do i := i + 1
      if i == start then throw "Empty attribute in format string"
      path := path.push (.attr (sliceChars cs start i))
    else if cs[i]! == '[' then
      let start := i + 1
      i := start
      while i < n && cs[i]! != ']' do i := i + 1
      if i ≥ n then throw "Missing ']' in format string"
      if i == start then throw "Empty attribute in format string"
      path := path.push (.index (sliceChars cs start i))
      i := i + 1
      if i < n && cs[i]! != '.' && cs[i]! != '[' then
        throw "Only '.' or '[' may follow ']' in format field specifier"
    else throw "Only '.' or '[' may follow ']' in format field specifier"
  return (arg, path)

mutual
/-- Compile a Python format string (CPython `MarkupIterator`). Errors are Python's
`ValueError` messages. -/
partial def compile (s : String) (depth : Nat := 2) : Except String (Array Piece) := do
  if depth == 0 then throw "Max string recursion exceeded"
  let cs := s.toList.toArray
  let n := cs.size
  let mut out : Array Piece := #[]
  let mut lit := ""
  let mut i := 0
  while i < n do
    let c := cs[i]!
    if c == '}' then
      if i + 1 < n && cs[i + 1]! == '}' then
        lit := lit.push '}'
        i := i + 2
      else throw "Single '}' encountered in format string"
    else if c == '{' then
      if i + 1 < n && cs[i + 1]! == '{' then
        lit := lit.push '{'
        i := i + 2
      else if i + 1 ≥ n then throw "Single '{' encountered in format string"
      else
        let mut count := 1
        let mut j := i + 1
        let mut nested := false
        while j < n && count > 0 do
          if cs[j]! == '{' then
            count := count + 1
            nested := true
          else if cs[j]! == '}' then count := count - 1
          j := j + 1
        if count > 0 then throw "expected '}' before end of string"
        if !lit.isEmpty then
          out := out.push (.lit lit)
          lit := ""
        out := out.push (← parseField (sliceChars cs (i + 1) (j - 1)) nested depth)
        i := j
    else
      lit := lit.push c
      i := i + 1
  if !lit.isEmpty then out := out.push (.lit lit)
  return out

/-- Parse the inside of a replacement field (CPython `parse_field`). -/
partial def parseField (t : String) (nested : Bool) (depth : Nat) : Except String Piece := do
  let cs := t.toList.toArray
  let n := cs.size
  let mut k := 0
  let mut stop := false
  while k < n && !stop do
    let c := cs[k]!
    if c == '{' then throw "unexpected '{' in field name"
    else if c == '[' then
      while k < n && cs[k]! != ']' do k := k + 1
      if k < n then k := k + 1
    else if c == ':' || c == '!' then stop := true
    else k := k + 1
  let name := sliceChars cs 0 k
  let mut conv : Option Char := none
  let mut spec := ""
  if k < n then
    if cs[k]! == '!' then
      if k + 1 ≥ n then throw "end of string while looking for conversion specifier"
      conv := some cs[k + 1]!
      if k + 2 < n then
        if cs[k + 2]! != ':' then throw "expected ':' after conversion specifier"
        spec := sliceChars cs (k + 3) n
    else spec := sliceChars cs (k + 1) n
  let (arg, path) ← splitFieldName name
  let specPieces ← if nested then compile spec (depth - 1)
    else pure (if spec.isEmpty then #[] else #[Piece.lit spec])
  return .field arg path conv specPieces
end

/-- Apply a conversion (`!s`, `!r`, `!a`). -/
def convert (v : FieldValue) : Option Char → Except String FieldValue
  | none => pure v
  | some 's' => pure (.str v.pyStr)
  | some 'r' => pure (.str v.pyRepr)
  | some 'a' => pure (.str v.pyAscii)
  | some c => throw s!"Unknown conversion specifier {c}"

/-- Render a compiled format string, looking up each field with `lookup arg path`. -/
partial def render [Monad m] [MonadExcept ε m] (pieces : Array Piece)
    (lookup : String → Array FieldAccess → m FieldValue) (err : String → ε) : m String := do
  let mut out := ""
  for p in pieces do
    match p with
    | .lit s => out := out ++ s
    | .field arg path conv spec =>
      let v ← lookup arg path
      let v ← match convert v conv with
        | .ok v => pure v
        | .error e => throw (err e)
      let specStr ← if spec.isEmpty then pure "" else render spec lookup err
      match formatValue v specStr with
      | .ok s => out := out ++ s
      | .error e => throw (err e)
  return out

end PyFormat
end Rich
