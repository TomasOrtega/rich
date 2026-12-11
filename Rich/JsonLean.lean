import Lean.Data.Json
import Rich.Repr
import Rich.PyNumber

/-!
# `Lean.Json` support for `Rich.Pretty` and `Rich.JSON`

`ToPretty Lean.Json`: JSON values pretty-print (and serialize with `JSON.fromData`) as the
Python values `json.loads` would give: objects → dicts, arrays → lists, numbers → ints or
floats, `null` → `None`. Kept in its own module so the rest of rich does not depend on the
`Lean` package.

`Lean.Json` keeps less information than Python's parser: objects store keys sorted (not in
input order), and a number becomes an int when its `Lean.Json` normal form has no exponent
(`-0.5e3` is normalized to `-500`, an int, where Python gives the float `-500.0`; `1.0` stays a
float). For exact `json.loads` semantics use `Rich.Json.loads`.

```lean
import Rich.JsonLean
#eval IO.println (Rich.prettyRepr (Lean.Json.parse "{\"b\": [1, 2.5, null]}").toOption.get!)
-- {'b': [1, 2.5, None]}
```
-/

namespace Rich

/-- Convert a `Lean.Json` value to the `PyValue` that Python's `json.loads` produces. -/
partial def PyValue.ofLeanJson : Lean.Json → PyValue
  | .null => .none
  | .bool b => .bool b
  | .num n =>
    if n.exponent == 0 then .int n.mantissa
    else .float (PyNumber.decimalToFloat (n.mantissa < 0) n.mantissa.natAbs (-(n.exponent : Int)))
  | .str s => .str s
  | .arr xs => .list (xs.map PyValue.ofLeanJson)
  | .obj kvs => .dict (kvs.foldl (fun acc k v => acc.push (.str k, PyValue.ofLeanJson v)) #[])

instance : ToPretty Lean.Json := ⟨PyValue.ofLeanJson⟩

end Rich
