import tests.Harness
import Rich.Json

namespace Tests.Parity.Json
open Rich

/-! Mirrors tests/gen/json_cases.py. -/

def DOC : String := "{\"name\": \"rich\", \"version\": 15, \"pi\": 3.14159, \"ok\": true, \"no\": false, \"nothing\": null, " ++
  "\"list\": [1, 2, {\"k\": \"v\"}], \"nested\": {\"a\": {\"b\": {\"c\": []}}}, \"empty\": {}}"

def NUMBERS : String := "[0, -0, 1, -1, 1.0, -0.0, 0.1, 1e16, 1E5, 1.5e-10, 2.5e+3, 1e400, -1e400, 1e-400, " ++
  "123456789012345678901234567890, 0.30000000000000004, 1.7976931348623157e308, 5e-324, " ++
  "9007199254740993, 9007199254740993.0, 3.141592653589793238462643383279, NaN, Infinity, -Infinity, " ++
  "100000000000000000000000.5, 0.000001, 1e-7, 12345678901234567890e-10]"

def STRINGS : String := "[\"plain\", \"caf\\u00e9\", \"\\ud83d\\ude00 emoji\", \"tab\\tnl\\n\", \"quote\\\" back\\\\ slash\\/\", \"\\b\\f\\r\", \"\\u0000\\u001f\\u007f\", \"中文\", \"\\u00ff\\u0100\"]"

def errorType (msg : String) : String :=
  if msg.startsWith "Out of range" || msg.startsWith "Exceeds the limit" then "ValueError"
  else if msg.startsWith "Object of type" || msg.startsWith "keys must be" || msg.startsWith "'<' not supported" then "TypeError"
  else "JSONDecodeError"

def showError (c : Console) (r : Except String JSON) : IO Unit :=
  match r with
  | .ok j => c.print j
  | .error e => c.print (Text.new s!"{errorType e}: {e}")

def j (c : Console) (s : String) (indent : JsonIndent := 2) (highlight := true) (ensureAscii := false)
    (sortKeys := false) : IO Unit :=
  c.print (JSON.new! s indent highlight (ensureAscii := ensureAscii) (sortKeys := sortKeys))

def pt (x y : Int) : PyValue := .namedtuple "Pt" #[("x", .int x), ("y", .int y)]
def s (x : String) : PyValue := .str x

def sortedSet : PyValue → Except String PyValue
  | .set xs => .ok (.list (xs.qsort fun a b => match a, b with | .int x, .int y => x < y | _, _ => false))
  | v => .error s!"Object of type {v.typeName} is not JSON serializable"

def cases : Array Case := #[
  { name := "json_basic", run := fun c => j c DOC },
  { name := "json_indent", run := fun c => do
      j c DOC (indent := .none)
      j c DOC (indent := 4)
      j c DOC (indent := 0)
      j c DOC (indent := .str "\t")
      j c DOC (indent := .str "--") },
  { name := "json_no_highlight", run := fun c => j c DOC (highlight := false) },
  { name := "json_numbers", run := fun c => do
      j c NUMBERS
      j c NUMBERS (indent := .none) },
  { name := "json_strings", run := fun c => do
      j c STRINGS
      j c STRINGS (ensureAscii := true) },
  { name := "json_sort_keys", run := fun c =>
      j c "{\"b\": 1, \"a\": {\"z\": 1, \"y\": [{\"d\": 1, \"c\": 2}]}, \"C\": 3, \"\u00e9\": 4, \"aa\": 5}" (sortKeys := true) },
  { name := "json_duplicates", run := fun c => do
      j c "{\"a\": 1, \"b\": 2, \"a\": 3}" (indent := .none)
      let keys := ", ".intercalate ((List.range 12).map fun i => s!"\"k{i}\": {i}")
      j c ("{" ++ keys ++ ", \"k3\": \"x\", \"k10\": \"y\", \"k0\": \"z\"}") (indent := .none) },
  { name := "json_empty", run := fun c => do
      for x in ["[]", "{}", "[[]]", "{\"a\": {}}", "\"\"", "null", "true", "0", "  [ 1 , 2 ]  ",
                "[{}, [], [[]], {\"x\": []}]"] do
        j c x },
  { name := "json_from_data", run := fun c => do
      c.print (JSON.fromData! (PyValue.dict #[(s "tuple", .tuple #[.int 1, .int 2]), (s "pt", pt 1 2),
        (.int 1, s "true key"), (.float 2.5, s "float key"), (.none, s "none key"), (.bool false, s "false key"),
        (s "list", .list #[.none, .bool true, .float 1.5, s "s"])]))
      c.print (JSON.fromData! (PyValue.dict #[(.tuple #[.int 1, .int 2], s "skipped"), (s "kept", .int 1)]) (skipKeys := true))
      c.print (JSON.fromData! (PyValue.dict #[(.tuple #[.int 1, .int 2], s "skipped")]) (skipKeys := true))
      c.print (JSON.fromData! (PyValue.dict #[(s "s", .set #[.int 3, .int 1, .int 2])]) (default := some sortedSet))
      c.print (JSON.fromData! (PyValue.list #[.float (0.0 / 0.0), .float (1.0 / 0.0), .float (-1.0 / 0.0)]))
      c.print (JSON.fromData! "just a string")
      c.print (JSON.fromData! (PyValue.dict #[(s "b", .int 1), (s "a", .int 2), (s "c", .dict #[(s "y", .int 1), (s "x", .int 2)])])
        (sortKeys := true) (indent := 1))
      c.print (JSON.fromData! (PyValue.dict #[(.int 3, s "c"), (.int 1, s "a"), (.float 2.5, s "b")]) (sortKeys := true)) },
  { name := "json_errors", run := fun c => do
      showError c (JSON.fromData? (PyValue.list #[.float (0.0 / 0.0)]) (allowNan := false))
      showError c (JSON.fromData? (PyValue.dict #[(s "s", .set #[.int 1])]))
      showError c (JSON.fromData? (PyValue.dict #[(.tuple #[.int 1, .int 2], .int 1)]))
      showError c (JSON.fromData? (PyValue.bytes "bytes".toUTF8))
      showError c (JSON.fromData? (PyValue.dict #[(s "a", .int 1), (.int 2, .int 3)]) (sortKeys := true))
      for bad in ["", "[", "[1,]", "{\"a\": 1,}", "{\"a\" 1}", "{1: 2}", "\"abc", "\"a\\x\"", "\"\\u12\"", "[1 2]", "tru",
                  "1 2", "\"tab\there\"", "\n\n  [1,\n  oops]", "-", "01", "[1.]", "{", "{\"a\"", "{\"a\":", "[1,"] do
        showError c (JSON.new? bad) },
  { name := "json_narrow", width := 20, run := fun c =>
      j c "{\"a long key name here\": \"a long value that does not fit\", \"n\": [1, 2, 3]}" },
  { name := "json_print_json", width := 30, run := fun c => do
      c.printJson (some "{\"a long key name here\": \"a long value that does not fit\", \"n\": [1, 2, 3]}")
      c.printJson (data := some (PyValue.dict #[(s "x", .list #[.int 1, .int 2]), (s "y", .none)]))
      c.printJson (some "[1, 2]") (indent := .none) (highlight := false)
      c.printJson (data := none) },
  { name := "json_benchmark", width := 100, run := fun c => do
      let txt ← IO.FS.readFile ("bench" / "data" / "sample.json")
      c.print (JSON.new! txt) }
]

end Tests.Parity.Json
