import Rich.Json

open Rich

private def check (name : String) (got expected : Except String String) : IO Unit := do
  let same := match got, expected with
    | .ok a, .ok b => a == b
    | .error a, .error b => a == b
    | _, _ => false
  if !same then
    throw (IO.userError s!"{name}: expected {reprStr expected}, got {reprStr got}")

/-- Check both insertion orders against an explicitly specified mathematical order. -/
private def checkOrder (name : String) (lower upper : PyValue) : IO Unit := do
  let sorted := PyValue.dict #[(lower, .str "lower"), (upper, .str "upper")]
  let reversed := PyValue.dict #[(upper, .str "upper"), (lower, .str "lower")]
  let expected := Json.dumps sorted
  check (name ++ " / already sorted") (Json.dumps sorted (sortKeys := true)) expected
  check (name ++ " / reversed") (Json.dumps reversed (sortKeys := true)) expected

def main : IO Unit := do
  check "empty dictionary" (Json.dumps (.dict #[]) (sortKeys := true)) (.ok "{}")
  check "singleton None key" (Json.dumps (.dict #[(.none, .str "x")]) (sortKeys := true))
    (.ok "{\"null\": \"x\"}")
  check "singleton skipped key"
    (Json.dumps (.dict #[(.tuple #[.int 1], .str "x")]) (sortKeys := true) (skipKeys := true))
    (.ok "{}")
  check "singleton unsupported key"
    (Json.dumps (.dict #[(.tuple #[.int 1], .str "x")]) (sortKeys := true))
    (.error "keys must be str, int, float, bool or None, not tuple")
  check "incomparable keys remain errors"
    (Json.dumps (.dict #[(.none, .int 0), (.str "x", .int 1)]) (sortKeys := true))
    (.error "'<' not supported between instances of 'str' and 'NoneType'")
  checkOrder "positive 2^53 boundary" (.float 9007199254740992.0) (.int 9007199254740993)
  checkOrder "negative 2^53 boundary" (.int (-9007199254740993)) (.float (-9007199254740992.0))
  checkOrder "positive fraction" (.int 1) (.float 1.5)
  checkOrder "negative fraction" (.float (-1.5)) (.int (-1))
  checkOrder "negative to positive" (.int (-1)) (.float 0.5)
  checkOrder "positive subnormal" (.int 0) (.float (Float.ofBits 1))
  checkOrder "negative subnormal" (.float (Float.ofBits 0x8000000000000001)) (.int 0)
  checkOrder "negative zero" (.float (-0.0)) (.int 1)
  checkOrder "false versus fraction" (.bool false) (.float 0.5)
  checkOrder "true versus fraction" (.bool true) (.float 1.5)
  let huge : Int := 2 ^ 2000
  checkOrder "integer beyond finite doubles" (.float 1.7976931348623157e308) (.int huge)
  checkOrder "negative integer beyond finite doubles" (.int (-huge)) (.float (-1.7976931348623157e308))
  checkOrder "positive infinity" (.int huge) (.float PyNumber.inf)
  checkOrder "negative infinity" (.float (-PyNumber.inf)) (.int (-huge))
  let nanFirst := PyValue.dict #[(.float PyNumber.nan, .str "nan"), (.int huge, .str "int")]
  let nanLast := PyValue.dict #[(.int huge, .str "int"), (.float PyNumber.nan, .str "nan")]
  check "unordered NaN first stays first" (Json.dumps nanFirst (sortKeys := true)) (Json.dumps nanFirst)
  check "unordered NaN last stays last" (Json.dumps nanLast (sortKeys := true)) (Json.dumps nanLast)
  IO.println "JSON sorting: 35 regression checks passed"
