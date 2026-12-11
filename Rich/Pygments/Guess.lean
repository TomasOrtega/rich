import Std.Data.HashMap
import Rich.Regex
import Rich.Util
import Rich.Pygments.Lexers

/-!
# Lexer guessing (`guess_lexer_for_filename`, `analyse_text`)

`guessLexerForFilename` follows pygments: every builtin lexer (ported or not) whose `filenames`
or `alias_filenames` glob matches the base name is a candidate; a single candidate wins,
otherwise candidates are ranked by `analyse_text` score, primary pattern, priority and class
name. `analyse_text` is ported for the lexers that compete for the common extensions
(`.js .html .xml .css .sql .h .lean` …) and for the ported lexers; other lexers score `0.0`.
-/

namespace Rich.Pygments
open Rich.Regex (Regex)

/-- `fnmatch.fnmatchcase(name, pattern)` (as `re.compile(fnmatch.translate(glob)).match`). -/
partial def fnmatch (name pattern : String) : Bool :=
  go name.toList.toArray pattern.toList.toArray 0 0
where
  go (s p : Array Char) (i j : Nat) : Bool :=
    if j ≥ p.size then i == s.size
    else
      let c := p[j]!
      if c == '*' then
        (List.range (s.size - i + 1)).any fun k => go s p (i + k) (j + 1)
      else if c == '?' then i < s.size && go s p (i + 1) (j + 1)
      else if c == '[' then
        match bracket p (j + 1) with
        | none => i < s.size && s[i]! == '[' && go s p (i + 1) (j + 1)
        | some (neg, items, j') =>
          i < s.size &&
            (let ch := s[i]!
             let hit := items.any fun (a, b) => a ≤ ch && ch ≤ b
             hit != neg) && go s p (i + 1) j'
      else i < s.size && s[i]! == c && go s p (i + 1) (j + 1)
  /-- Parse a `[...]` set starting after `[`: (negated, ranges, index after `]`). -/
  bracket (p : Array Char) (j : Nat) : Option (Bool × Array (Char × Char) × Nat) := Id.run do
    let mut k := j
    let neg := k < p.size && p[k]! == '!'
    if neg then k := k + 1
    let start := k
    if k < p.size && p[k]! == ']' then k := k + 1
    while k < p.size && p[k]! != ']' do k := k + 1
    if k ≥ p.size then return none
    let mut items : Array (Char × Char) := #[]
    let mut q := start
    while q < k do
      if q + 2 < k && p[q + 1]! == '-' then
        items := items.push (p[q]!, p[q + 2]!)
        q := q + 3
      else
        items := items.push (p[q]!, p[q]!)
        q := q + 1
    return some (neg, items, k + 1)

/-- `os.path.basename`. -/
def basename (path : String) : String := ((path.splitOn "/").getLast?).getD path

/-- `os.path.splitext(path)[1]`. -/
def splitext (path : String) : String := Id.run do
  let cs := path.toList.toArray
  let sep := (List.range cs.size).foldl (fun acc i => if cs[i]! == '/' then some i else acc) none
  let dot := (List.range cs.size).foldl (fun acc i => if cs[i]! == '.' then some i else acc) none
  match dot with
  | none => return ""
  | some d =>
    let fnStart := match sep with | some s => s + 1 | none => 0
    if let some s := sep then if d < s then return ""
    -- skip leading dots of the file name
    let mut k := fnStart
    while k < d do
      if cs[k]! != '.' then return String.ofList (cs.extract d cs.size).toList
      k := k + 1
    return ""

private def rx (pat : String) (flags : Regex.Flags := {}) : Thunk Regex := Thunk.mk fun _ => Regex.compile! pat flags

private def found (r : Thunk Regex) (s : String) : Bool := (r.get.search s).isSome

private def splitPathRe := rx "[/\\\\ ]"
private def doctypeLookupRe := rx
  "\n    <!DOCTYPE\\s+(\n     [a-zA-Z_][a-zA-Z0-9]*\n     (?: \\s+      # optional in HTML5\n     [a-zA-Z_][a-zA-Z0-9]*\\s+\n     \"[^\"]*\")?\n     )\n     [^>]*>\n"
  { dotAll := true, multiline := true, verbose := true }
private def tagRe := rx "<([a-zA-Z][a-zA-Z0-9._:-]*)(\\s[^>]*)?>.*?</\\1\\s*>"
  { ignoreCase := true, dotAll := true, multiline := true }
private def xmlDeclRe := rx "\\s*<\\?xml[^>]*\\?>" { ignoreCase := true }
private def htmlRe := rx "html" { ignoreCase := true }

/-- `pygments.util.shebang_matches`. -/
def shebangMatches (text : String) (regex : String) : Bool := Id.run do
  let firstLine := ((text.splitOn "\n").head?.getD text).toLower
  if !firstLine.startsWith "#!" then return false
  let parts := (splitPathRe.get.split (Rich.strip (firstLine.drop 2).toString)).filter fun x =>
    !x.isEmpty && !x.startsWith "-"
  match parts.back? with
  | none => return false
  | some f =>
    match Regex.compile s!"^{regex}(\\.(exe|cmd|bat|bin))?$" { ignoreCase := true } with
    | .ok r => return (r.search f).isSome
    | .error _ => return false

/-- `pygments.util.html_doctype_matches`. -/
def htmlDoctypeMatches (text : String) : Bool :=
  let cs := Regex.toChars text
  match doctypeLookupRe.get.searchChars cs with
  | none => false
  | some m => match m.groupStr cs 1 with
    | some d => (htmlRe.get.match_ (Rich.strip d)).isSome
    | none => false

/-- `pygments.util.looks_like_xml`. -/
def looksLikeXml (text : String) : Bool :=
  (xmlDeclRe.get.match_ text).isSome || found doctypeLookupRe text ||
  found tagRe (Rich.slice text 0 1000)

/-- `make_analysator`: clamp to `[0, 1]`. -/
@[inline] private def clamp (x : Float) : Float := if x ≤ 0 then 0 else if x > 1 then 1 else x

private def bscore (b : Bool) (v : Float) : Float := if b then v else 0

private def djangoRe1 := rx "\\{%\\s*(block|extends)"
private def djangoRe2 := rx "\\{%\\s*if\\s*.*?%\\}"
private def djangoRe3 := rx "\\{\\{.*?\\}\\}"
private def django (t : String) : Float :=
  clamp (0.0 + bscore (found djangoRe1 t) 0.4 + bscore (found djangoRe2 t) 0.1 + bscore (found djangoRe3 t) 0.1)
private def erb (t : String) : Float := clamp (bscore ((t.splitOn "<%").length > 1 && (t.splitOn "%>").length > 1) 0.4)
private def phpRe := rx "<\\?(?!xml)"
private def php (t : String) : Float :=
  if shebangMatches t "php" then 1.0 else clamp (0.0 + bscore (found phpRe t) 0.3)
private def smartyRe1 := rx "\\{if\\s+.*?\\}.*?\\{/if\\}"
private def smartyRe2 := rx "\\{include\\s+file=.*?\\}"
private def smartyRe3 := rx "\\{foreach\\s+.*?\\}.*?\\{/foreach\\}"
private def smartyRe4 := rx "\\{\\$.*?\\}"
private def smarty (t : String) : Float :=
  clamp (0.0 + bscore (found smartyRe1 t) 0.15 + bscore (found smartyRe2 t) 0.15 +
    bscore (found smartyRe3 t) 0.15 + bscore (found smartyRe4 t) 0.01)
private def lassoRe1 := rx "<\\?lasso" { ignoreCase := true }
private def lassoRe2 := rx "local\\(" { ignoreCase := true }
private def contains (t s : String) : Bool := (t.splitOn s).length > 1
private def lasso (t : String) : Float :=
  clamp (0.0 + bscore (contains t "bin/lasso9") 0.8 + bscore (found lassoRe1 t) 0.4 + bscore (found lassoRe2 t) 0.4)
private def evoque (t : String) : Float := bscore (contains t "$evoque") 1.0
private def velRe1 := rx "#\\{?macro\\}?\\(.*?\\).*?#\\{?end\\}?" { dotAll := true }
private def velRe2 := rx "#\\{?if\\}?\\(.+?\\).*?#\\{?end\\}?" { dotAll := true }
private def velRe3 := rx "#\\{?foreach\\}?\\(.+?\\).*?#\\{?end\\}?" { dotAll := true }
private def velRe4 := rx "\\$!?\\{?[a-zA-Z_]\\w*(\\([^)]*\\))?(\\.\\w+(\\([^)]*\\))?)*\\}?"
private def velocity (t : String) : Float :=
  clamp (0.0 + bscore (found velRe1 t) 0.25 + bscore (found velRe2 t) 0.15 + bscore (found velRe3 t) 0.15 +
    bscore (found velRe4 t) 0.01)
private def html (t : String) : Float := bscore (htmlDoctypeMatches t) 0.5
private def xml (t : String) : Float := bscore (looksLikeXml t) 0.45
private def genshiRe1 := rx "\\$\\{.*?\\}"
private def genshiRe2 := rx "py:(.*?)=[\"']"
private def genshiBase (t : String) : Float :=
  0.0 + bscore (found genshiRe1 t) 0.2 + bscore (found genshiRe2 t) 0.2
private def genshi (t : String) : Float := clamp (genshiBase t + xml t - 0.01)
private def lassoCssRe := rx "\\w+:[^;]+;"
private def sqlJinjaRe1 := rx "\\{\\{\\s*ref\\(.*\\)\\s*\\}\\}"
private def sqlJinjaRe2 := rx "\\{\\{\\s*source\\(.*\\)\\s*\\}\\}"
private def sqlJinjaRe3 := rx "\\{%-?\\s*macro \\w+\\(.*\\)\\s*-?%\\}"
private def tsqlGoRe := rx "\\bgo\\b" { ignoreCase := true }
private def tsqlVariableRe := rx "@[a-zA-Z_]\\w*\\b"
private def tsqlDeclareRe := rx "\\bdeclare\\s+@" { ignoreCase := true }
private def backtickNameRe := rx "`[a-zA-Z_]\\w*`"
private def bracketNameRe := rx "\\[[a-zA-Z_]\\w*\\]"
private def tsql (t : String) : Float := Id.run do
  if found tsqlDeclareRe t then return 1.0
  let bt := (backtickNameRe.get.finditer t).size
  let br := (bracketNameRe.get.finditer t).size
  let mut rating : Float := 0
  if bt + br ≥ 1 && br ≥ 2 * bt then rating := rating + 0.5
  else if br > bt then rating := rating + 0.2
  else if br > 0 then rating := rating + 0.1
  if found tsqlVariableRe t then rating := rating + 0.1
  if found tsqlGoRe t then rating := rating + 0.1
  return clamp rating
private def cRe1 := rx "^\\s*#include [<\"]" { multiline := true }
private def cRe2 := rx "^\\s*#ifn?def " { multiline := true }
private def cppRe := rx "#include <[a-z_]+>"
private def ocKeywords := rx "@(?:end|implementation|protocol)"
private def ocNumber := rx "@[0-9]+"
private def ocMessage := rx "\\[\\s*[a-zA-Z_]\\w*\\s+(?:[a-zA-Z_]\\w*\\s*\\]|(?:[a-zA-Z_]\\w*)?:)"
private def lean3Re := rx "^import [a-z]" { multiline := true }
private def lean4Re := rx "^import [A-Z]" { multiline := true }
private def makeRe := rx "\\$\\([A-Z_]+\\)"

/-- `LexerClass.analyse_text(text)` (already clamped to `[0, 1]`); `0.0` for lexers whose
heuristic is not ported. -/
def analyseText (cls : String) (t : String) : Float :=
  match cls with
  | "JavascriptDjangoLexer" | "CssDjangoLexer" => clamp (django t - 0.05)
  | "JavascriptErbLexer" | "CssErbLexer" => clamp (erb t - 0.05)
  | "JavascriptGenshiLexer" | "CssGenshiLexer" => clamp (genshi t - 0.05)
  | "JavascriptPhpLexer" => php t
  | "JavascriptSmartyLexer" | "CssSmartyLexer" => clamp (smarty t - 0.05)
  | "LassoJavascriptLexer" => clamp (lasso t - 0.05)
  | "EvoqueHtmlLexer" | "EvoqueXmlLexer" | "EvoqueLexer" => evoque t
  | "HtmlDjangoLexer" => clamp (django t - 0.01 + bscore (htmlDoctypeMatches t) 0.5)
  | "HtmlGenshiLexer" => clamp (genshiBase t + html t - 0.01)
  | "HtmlLexer" => html t
  | "HtmlPhpLexer" => clamp (php t - 0.01 + bscore (htmlDoctypeMatches t) 0.5)
  | "HtmlSmartyLexer" => clamp (smarty t - 0.01 + bscore (htmlDoctypeMatches t) 0.5)
  | "LassoHtmlLexer" => clamp (lasso t - 0.01 + bscore (htmlDoctypeMatches t) 0.5)
  | "RhtmlLexer" => clamp (erb t - 0.01 + bscore (htmlDoctypeMatches t) 0.5)
  | "GenshiLexer" => genshi t
  | "LassoXmlLexer" => clamp (lasso t - 0.01 + bscore (looksLikeXml t) 0.4)
  | "VelocityXmlLexer" => clamp (velocity t - 0.01 + bscore (looksLikeXml t) 0.4)
  | "XmlDjangoLexer" => clamp (django t - 0.01 + bscore (looksLikeXml t) 0.4)
  | "XmlErbLexer" => clamp (erb t - 0.01 + bscore (looksLikeXml t) 0.4)
  | "XmlLexer" => xml t
  | "XmlPhpLexer" => clamp (php t - 0.01 + bscore (looksLikeXml t) 0.4)
  | "XmlSmartyLexer" => clamp (smarty t - 0.01 + bscore (looksLikeXml t) 0.4)
  | "CssPhpLexer" => clamp (php t - 0.05)
  | "LassoCssLexer" =>
    clamp (lasso t - 0.05 + bscore (found lassoCssRe t) 0.1 + bscore (contains t "padding:") 0.1)
  | "DjangoLexer" => django t
  | "ErbLexer" => erb t
  | "PhpLexer" => php t
  | "SmartyLexer" => smarty t
  | "LassoLexer" => lasso t
  | "VelocityLexer" => velocity t
  | "SqlJinjaLexer" =>
    clamp (0.0 + bscore (found sqlJinjaRe1 t) 0.4 + bscore (found sqlJinjaRe2 t) 0.25 +
      bscore (found sqlJinjaRe3 t) 0.15)
  | "TransactSqlLexer" => tsql t
  | "CLexer" => if found cRe1 t || found cRe2 t then 0.1 else 0
  | "CppLexer" => if found cppRe t then 0.2 else if contains t "using namespace " then 0.4 else 0
  | "ObjectiveCLexer" =>
    if found ocKeywords t then 1.0 else if contains t "@\"" then 0.8
    else if found ocNumber t then 0.7 else if found ocMessage t then 0.8 else 0
  | "Lean3Lexer" => bscore (found lean3Re t) 0.1
  | "Lean4Lexer" => bscore (found lean4Re t) 0.1
  | "PythonLexer" =>
    bscore (shebangMatches t "pythonw?(3(\\.\\d)?)?" || contains (Rich.slice t 0 1000) "import ") 1.0
  | "BashLexer" => if shebangMatches t "(ba|z|)sh" then 1.0 else bscore (t.startsWith "$ ") 0.2
  | "DiffLexer" =>
    if t.startsWith "Index: " || t.startsWith "diff " then 1.0 else bscore (t.startsWith "--- ") 0.9
  | "IniLexer" => Id.run do
    let cs := t.toList.toArray
    let npos := (List.range cs.size).find? (cs[·]! == '\n')
    match npos with
    | none => return 0
    | some n => if n < 3 then return 0
                return bscore (cs[0]! == '[' && cs[n - 1]! == ']') 0.8
  | "MakefileLexer" => bscore (found makeRe t) 0.1
  | "TextLexer" => 0.01
  | _ => 0

/-- `pygments.lexers.guess_lexer_for_filename(fn, text)`: the chosen lexer's mapping entry. -/
def guessLexerForFilename (fn text : String) : Option LexerInfo := Id.run do
  let name := basename fn
  let mut matching : Array (LexerInfo × Bool) := #[]
  for info in lexerInfos.get do
    let mut primary : Option Bool := none
    if info.filenames.any (fnmatch name) then primary := some true
    if info.aliasFilenames.any (fnmatch name) then primary := some false
    if let some p := primary then matching := matching.push (info, p)
  if matching.isEmpty then return none
  if matching.size == 1 then return some matching[0]!.1
  let mut best : Option (Float × Bool × Float × String × LexerInfo) := none
  for (info, p) in matching do
    let rv := analyseText info.className text
    if rv == 1.0 then return some info
    let key := (rv, p, info.priority, info.className, info)
    best := match best with
      | none => some key
      | some b =>
        let (r, q, pr, n, _) := b
        -- Python sorts ascending and takes the last: keep the greatest key
        let gt := if rv != r then rv > r else if p != q then p else if info.priority != pr then info.priority > pr
          else info.className > n
        if gt then some key else some b
  return best.map (·.2.2.2.2)

/-- rich `Syntax.guess_lexer`: alias of the guessed lexer, or `"default"`. -/
def guessLexerName (path : String) (code : Option String := none) : String :=
  let byFile := match code with
    | some c => if c.isEmpty then none else guessLexerForFilename path c
    | none => none
  let info := byFile <|> (
    let ext := splitext path
    if ext.isEmpty then none
    else findLexerInfoByName (String.ofList (ext.toList.dropWhile (· == '.'))).toLower)
  match info with
  | some i => i.aliases[0]?.getD i.name
  | none => "default"

end Rich.Pygments
