import Std.Time

/-!
# Dates and times, Python style

A small `datetime` analog for rich's log times and progress columns:

* `DateTime` with `now` (local time) and `strftime`, which follows CPython's `strftime`
  in the C locale on glibc, including the glibc extensions `%e %k %l %-d %F %T %D %R %r %C %s %u %V %G %g`.
  `%s` treats a naive datetime as UTC (CPython uses the local time zone).
* `formatTimedelta` = `str(datetime.timedelta(seconds=…))`.
-/

namespace Rich

structure DateTime where
  year : Int
  month : Nat
  day : Nat
  hour : Nat := 0
  minute : Nat := 0
  second : Nat := 0
  microsecond : Nat := 0
  /-- Offset from UTC in seconds, for an aware datetime (`%z`). -/
  utcOffset : Option Int := none
  /-- Time zone name (`%Z`). -/
  tzName : Option String := none
  deriving Inhabited, BEq, Repr

namespace DateTime

/-- Days since 1970-01-01 of a proleptic Gregorian date (Howard Hinnant's algorithm). -/
def daysFromCivil (y : Int) (m d : Nat) : Int :=
  let y := if m ≤ 2 then y - 1 else y
  let era := (if y ≥ 0 then y else y - 399) / 400
  let yoe := y - era * 400
  let mp : Int := if m > 2 then m - 3 else m + 9
  let doy := (153 * mp + 2) / 5 + d - 1
  let doe := yoe * 365 + yoe / 4 - yoe / 100 + doy
  era * 146097 + doe - 719468

def isLeap (y : Int) : Bool := (y % 4 == 0 && y % 100 != 0) || y % 400 == 0

/-- Python `weekday()`: Monday = 0 … Sunday = 6. -/
def weekday (dt : DateTime) : Nat :=
  -- 1970-01-01 was a Thursday (3)
  ((daysFromCivil dt.year dt.month dt.day + 3) % 7).toNat

/-- Day of the year, 1-based. -/
def yearDay (dt : DateTime) : Nat :=
  (daysFromCivil dt.year dt.month dt.day - daysFromCivil dt.year 1 1 + 1).toNat

/-- ISO 8601 `(year, week, weekday 1–7)`. -/
def isoCalendar (dt : DateTime) : Int × Nat × Nat :=
  let wd := dt.weekday + 1
  let d := daysFromCivil dt.year dt.month dt.day
  -- Thursday of this ISO week decides the ISO year
  let thu := d - (wd : Int) + 4
  let isoYear := Id.run do
    let mut y := dt.year
    if thu < daysFromCivil y 1 1 then y := y - 1
    else if thu ≥ daysFromCivil (y + 1) 1 1 then y := y + 1
    return y
  let week := ((thu - daysFromCivil isoYear 1 1) / 7 + 1).toNat
  (isoYear, week, wd)

def dayNames : Array String := #["Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"]
def monthNames : Array String := #["January", "February", "March", "April", "May", "June", "July",
  "August", "September", "October", "November", "December"]

def pad (n : Nat) (width : Nat) (c : Char := '0') : String :=
  let s := toString n
  "".pushn c (width - s.length) ++ s

def padInt (n : Int) (width : Nat) : String :=
  if n < 0 then "-" ++ pad n.natAbs (width - 1) else pad n.toNat width

/-- Seconds since the epoch, treating the datetime as UTC shifted by `utcOffset` (or local = UTC). -/
def epochSeconds (dt : DateTime) : Int :=
  daysFromCivil dt.year dt.month dt.day * 86400 + dt.hour * 3600 + dt.minute * 60 + dt.second
    - dt.utcOffset.getD 0

/-- CPython `datetime.strftime(fmt)` in the C locale (glibc). -/
partial def strftime (dt : DateTime) (fmt : String) : String := Id.run do
  let cs := fmt.toList.toArray
  let mut out := ""
  let mut i := 0
  let hour12 := if dt.hour % 12 == 0 then 12 else dt.hour % 12
  let wd := dt.weekday
  let sunWd := (wd + 1) % 7
  while i < cs.size do
    let c := cs[i]!
    if c != '%' || i + 1 ≥ cs.size then
      out := out.push c; i := i + 1; continue
    let mut j := i + 1
    -- glibc flag: '-' (no padding), '_' (space padding), '0'
    let mut flag : Option Char := none
    if cs[j]! == '-' || cs[j]! == '_' || cs[j]! == '0' then
      if j + 1 < cs.size then flag := some cs[j]!; j := j + 1
    let d := cs[j]!
    let num (n : Nat) (w : Nat) (defPad : Char := '0') : String :=
      match flag with
      | some '-' => toString n
      | some '_' => pad n w ' '
      | some '0' => pad n w '0'
      | _ => pad n w defPad
    let piece : String := match d with
      | 'a' => (dayNames[wd]!.take 3).toString
      | 'A' => dayNames[wd]!
      | 'b' | 'h' => (monthNames[dt.month - 1]!.take 3).toString
      | 'B' => monthNames[dt.month - 1]!
      | 'c' => strftime dt "%a %b %e %H:%M:%S %Y"
      | 'C' => num (dt.year / 100).toNat 2
      | 'd' => num dt.day 2
      | 'D' => strftime dt "%m/%d/%y"
      | 'e' => num dt.day 2 ' '
      | 'f' => pad dt.microsecond 6
      | 'F' => strftime dt "%Y-%m-%d"
      | 'g' => num ((isoCalendar dt).1 % 100).toNat 2
      | 'G' => toString (isoCalendar dt).1
      | 'H' => num dt.hour 2
      | 'I' => num hour12 2
      | 'j' => num dt.yearDay 3
      | 'k' => num dt.hour 2 ' '
      | 'l' => num hour12 2 ' '
      | 'm' => num dt.month 2
      | 'M' => num dt.minute 2
      | 'n' => "\n"
      | 'p' => if dt.hour < 12 then "AM" else "PM"
      | 'P' => if dt.hour < 12 then "am" else "pm"
      | 'r' => strftime dt "%I:%M:%S %p"
      | 'R' => strftime dt "%H:%M"
      | 's' => toString dt.epochSeconds
      | 'S' => num dt.second 2
      | 't' => "\t"
      | 'T' => strftime dt "%H:%M:%S"
      | 'u' => toString (wd + 1)
      | 'U' => num ((dt.yearDay + 6 - sunWd) / 7) 2
      | 'V' => num (isoCalendar dt).2.1 2
      | 'w' => toString sunWd
      | 'W' => num ((dt.yearDay + 6 - wd) / 7) 2
      | 'x' => strftime dt "%m/%d/%y"
      | 'X' => strftime dt "%H:%M:%S"
      | 'y' => num (dt.year % 100).toNat 2
      | 'Y' => padInt dt.year 4
      | 'z' => match dt.utcOffset with
        | none => ""
        | some off =>
          let a := off.natAbs
          let base := (if off < 0 then "-" else "+") ++ pad (a / 3600) 2 ++ pad (a % 3600 / 60) 2
          if a % 60 != 0 then base ++ pad (a % 60) 2 else base
      | 'Z' => dt.tzName.getD ""
      | '%' => "%"
      | other => "%" ++ (match flag with | some f => toString f | none => "") ++ toString other
    out := out ++ piece
    i := j + 1
  return out

/-- Current local date and time. -/
def now : IO DateTime := do
  let t ← Std.Time.PlainDateTime.now
  return {
    year := t.year.toInt, month := t.month.toNat, day := t.day.toNat,
    hour := t.hour.toNat, minute := t.minute.toNat, second := t.second.toNat,
    microsecond := t.nanosecond.toNat / 1000 }

/-- Python `datetime.isoformat()`. -/
def isoformat (dt : DateTime) (sep : Char := 'T') : String :=
  let base := s!"{padInt dt.year 4}-{pad dt.month 2}-{pad dt.day 2}{sep}{pad dt.hour 2}:{pad dt.minute 2}:{pad dt.second 2}"
  let base := if dt.microsecond != 0 then base ++ "." ++ pad dt.microsecond 6 else base
  match dt.utcOffset with
  | none => base
  | some off =>
    let a := off.natAbs
    base ++ (if off < 0 then "-" else "+") ++ pad (a / 3600) 2 ++ ":" ++ pad (a % 3600 / 60) 2

end DateTime

/-- Python `str(datetime.timedelta(seconds=s, microseconds=us))`. -/
def formatTimedelta (seconds : Int) (microseconds : Nat := 0) : String :=
  let days := seconds / 86400        -- floor division (Int.div rounds toward −∞ for `/`)
  let rem := (seconds - days * 86400).toNat
  let hms := s!"{rem / 3600}:{DateTime.pad (rem % 3600 / 60) 2}:{DateTime.pad (rem % 60) 2}"
  let hms := if microseconds != 0 then hms ++ "." ++ DateTime.pad microseconds 6 else hms
  if days == 0 then hms
  else s!"{days} day{if days.natAbs == 1 then "" else "s"}, {hms}"

end Rich
