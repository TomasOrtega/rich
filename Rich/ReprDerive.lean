import Lean.Elab.Deriving.Basic
import Lean.Elab.Deriving.Util
import Rich.Repr

/-!
# `deriving ToPretty`

A deriving handler for `Rich.ToPretty` (kept in its own module because it needs the Lean
compiler API; import it only where you derive instances).

* A **structure** pretty-prints as a Python dataclass, `Name(field=value, …)`; fields
  inherited with `extends` are included, type and proof fields are omitted.
* An **inductive type** pretty-prints each constructor like a rich-repr object:
  `Type.ctor(arg, …)`, with `name=value` for named explicit arguments and positional values for
  anonymous ones; a constructor without explicit arguments prints as `Type.ctor`.
* `deriving RichReprAuto` (or `RichReprAngular`) instead derives a `ToPretty` instance in the
  style of a class decorated with `@rich.repr.auto` (or `@rich.repr.auto(angular=True)`):
  fields without a default value are positional, fields with a default are `name=value` and
  hidden when equal to the default, as rich's generated `__rich_repr__` does for `__init__`
  parameters. A default that depends on other fields is computed from the value's own fields.
  In structures with type or proof fields, defaulted fields are always shown. (No
  `RichReprAuto` instance is created; the class only selects the style.)

```lean
import Rich.ReprDerive
open Rich

structure Point where
  x : Int
  y : Int
deriving ToPretty

inductive Shape where
  | circle (center : Point) (radius : Float)
  | poly : List Point → Shape
  | empty
deriving ToPretty

#eval IO.println (prettyRepr [Shape.circle ⟨0, 0⟩ 1.5, .poly [⟨1, 2⟩], .empty])
-- [Shape.circle(center=Point(x=0, y=0), radius=1.5), Shape.poly([Point(x=1, y=2)]), Shape.empty]

structure Bird where
  name : String
  eats : List String
  fly : Bool := true
deriving RichReprAuto

#eval IO.println (prettyRepr ({ name := "gull", eats := ["fish"] } : Bird))
-- Bird('gull', ['fish'])
```
-/

namespace Rich.ReprDerive
open Lean Elab Command Term Meta Deriving
open Lean.Parser.Term

private def lastName (n : Name) : String :=
  match n with
  | .str _ s => s
  | _ => toString n

/-- What a derived instance looks like. -/
private inductive Style where
  /-- `deriving ToPretty`: a dataclass for structures, `Type.ctor(…)` for inductives. -/
  | dataclass
  /-- `deriving RichReprAuto`/`RichReprAngular`: `@rich.repr.auto(angular=…)`. -/
  | auto (angular : Bool)

/-- The default value of field `f` given the other fields of `target` (all data fields), as
syntax: `({ g := target.g, … } : T).f`, which the elaborator fills in with `f`'s default. -/
private def defaultValue? (structName : Name) (parent : Option Name) (targetType : Term) (target : Ident)
    (fields : Array Name) (f : Name) : TermElabM (Option Term) := do
  let env ← getEnv
  if ((getDefaultFnForField? env structName f) <|> (parent.bind (getDefaultFnForField? env · f))).isNone then
    return none
  let mut flds : Array (TSyntax ``Lean.Parser.Term.structInstField) := #[]
  for g in fields do
    if g != f then
      flds := flds.push (← `(Lean.Parser.Term.structInstField| $(mkIdent g):ident := $target.$(mkIdent g):ident))
  return some (← `((({ $[$flds:structInstField],* } : $targetType)).$(mkIdent f):ident))

private def mkBodyForStruct (style : Style) (header : Header) (indVal : InductiveVal) : TermElabM Term := do
  let env ← getEnv
  let ctorVal ← getConstInfoCtor indVal.ctors.head!
  let fieldNames := getStructureFields env indVal.name
  let numParams := indVal.numParams
  let target := mkIdent header.targetNames[0]!
  let nameLit := Syntax.mkStrLit (lastName indVal.name)
  forallTelescopeReducing ctorVal.type fun xs _ => do
    if xs.size != numParams + fieldNames.size then
      throwError "'deriving ToPretty' failed, unexpected number of fields in structure"
    -- (field name, declaring parent if inherited)
    let mut fields : Array (Name × Option Name) := #[]
    let mut allData := true
    for h : i in [0:fieldNames.size] do
      let fieldName := fieldNames[i]
      let x := xs[numParams + i]!
      if (← isType x <||> isProof x) then
        allData := false
        continue
      match isSubobjectField? env indVal.name fieldName with
      | some parent =>
        for f in getStructureFieldsFlattened env parent (includeSubobjectFields := false) do
          fields := fields.push (f, some parent)
      | none => fields := fields.push (fieldName, none)
    match style with
    | .dataclass =>
      let mut pairs : Array Term := #[]
      for (f, _) in fields do
        let lit := Syntax.mkStrLit (toString f)
        pairs := pairs.push (← `(($lit, Rich.ToPretty.toPretty ($target.$(mkIdent f):ident))))
      `(Rich.PyValue.dataclass $nameLit #[$pairs,*])
    | .auto angular =>
      let mut args : Array Term := #[]
      for (f, parent) in fields do
        let value ← `(Rich.ToPretty.toPretty ($target.$(mkIdent f):ident))
        let lit := Syntax.mkStrLit (toString f)
        if !allData then
          -- with type or proof fields we can't rebuild the structure to find the default
          let hasDefault := ((getDefaultFnForField? env indVal.name f) <|>
            (parent.bind (getDefaultFnForField? env · f))).isSome
          args := args.push (← if hasDefault then `(Rich.RichArg.kw $lit $value) else `(Rich.RichArg.pos $value))
          continue
        match ← defaultValue? indVal.name parent header.targetType target (fields.map (·.1)) f with
        | some d => args := args.push (← `(Rich.RichArg.kwDefault $lit $value (Rich.ToPretty.toPretty $d)))
        | none => args := args.push (← `(Rich.RichArg.pos $value))
      let ang ← if angular then `(true) else `(false)
      `(Rich.PyValue.richRepr $nameLit #[$args,*] $ang)

private def mkBodyForInduct (style : Style) (header : Header) (indVal : InductiveVal) (auxFunName : Name) :
    TermElabM Term := do
  let discrs ← mkDiscrs header indVal
  let angular := match style with
    | .auto a => a
    | .dataclass => false
  let mut alts : Array (TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  for ctorName in indVal.ctors do
    let ctorInfo ← getConstInfoCtor ctorName
    let alt ← forallTelescopeReducing ctorInfo.type fun xs _ => do
      let mut patterns := #[]
      for _ in [0:indVal.numIndices] do
        patterns := patterns.push (← `(_))
      let mut ctorArgs := #[]
      let mut args : Array Term := #[]
      let ctorLit := Syntax.mkStrLit (lastName indVal.name ++ "." ++ lastName ctorName)
      for h : i in [0:xs.size] do
        let x := xs[i]
        let a ← mkIdent <$> if i < indVal.numParams then pure header.argNames[i]! else mkFreshUserName `a
        if i < indVal.numParams then
          ctorArgs := ctorArgs.push (← `(_))
        else
          ctorArgs := ctorArgs.push a
        if i < indVal.numParams then continue
        let decl ← x.fvarId!.getDecl
        if !decl.binderInfo.isExplicit then continue
        if (← isType x <||> isProof x) then continue
        let value ← if (← inferType x).isAppOf indVal.name then `($(mkIdent auxFunName):ident $a:ident)
          else `(Rich.ToPretty.toPretty $a:ident)
        let userName := decl.userName
        if userName.hasMacroScopes || userName.isInaccessibleUserName || userName.isAnonymous then
          args := args.push (← `(Rich.RichArg.pos $value))
        else
          let keyLit := Syntax.mkStrLit (lastName userName)
          args := args.push (← `(Rich.RichArg.kw $keyLit $value))
      patterns := patterns.push (← `(@$(mkIdent ctorName):ident $ctorArgs:term*))
      let ang ← if angular then `(true) else `(false)
      let rhs ← if args.isEmpty && !angular then `(Rich.PyValue.raw $ctorLit)
        else `(Rich.PyValue.richRepr $ctorLit #[$args,*] $ang)
      `(matchAltExpr| | $[$patterns:term],* => $rhs:term)
    alts := alts.push alt
  `(match $[$discrs],* with $alts:matchAlt*)

private def mkAuxFunction (style : Style) (ctx : Deriving.Context) (i : Nat) : TermElabM Command := do
  let auxFunName := ctx.auxFunNames[i]!
  let indVal := ctx.typeInfos[i]!
  let header ← mkHeader ``Rich.ToPretty 1 indVal
  let mut body ← if isStructure (← getEnv) indVal.name then mkBodyForStruct style header indVal
    else mkBodyForInduct style header indVal auxFunName
  if ctx.usePartial then
    let letDecls ← mkLocalInstanceLetDecls ctx ``Rich.ToPretty header.argNames
    body ← mkLet letDecls body
  let binders := header.binders
  if ctx.usePartial then
    `(partial def $(mkIdent auxFunName):ident $binders:bracketedBinder* : Rich.PyValue := $body:term)
  else
    `(def $(mkIdent auxFunName):ident $binders:bracketedBinder* : Rich.PyValue := $body:term)

private def mkToPrettyCmds (style : Style) (declName : Name) : TermElabM (Array Syntax) := do
  let ctx ← mkContext ``Rich.ToPretty "toPretty" declName
  let mut auxDefs := #[]
  for i in [0:ctx.typeInfos.size] do
    auxDefs := auxDefs.push (← mkAuxFunction style ctx i)
  let block ← `(mutual
     $auxDefs:command*
    end)
  return #[block] ++ (← mkInstanceCmds ctx ``Rich.ToPretty #[declName])

private def mkHandler (style : Style) (declNames : Array Name) : CommandElabM Bool := do
  if (← declNames.allM isInductive) then
    for declName in declNames do
      withoutExposeFromCtors declName do
        let cmds ← liftTermElabM <| mkToPrettyCmds style declName
        cmds.forM elabCommand
    return true
  else
    return false

/-- The `deriving ToPretty` handler (dataclass style). -/
def mkToPrettyInstanceHandler : Array Name → CommandElabM Bool := mkHandler .dataclass

initialize
  registerDerivingHandler ``Rich.ToPretty mkToPrettyInstanceHandler
  registerDerivingHandler ``Rich.RichReprAuto (mkHandler (.auto false))
  registerDerivingHandler ``Rich.RichReprAngular (mkHandler (.auto true))

end Rich.ReprDerive
