import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}

// §9.1.1.3 function env slots, like quickjs pseudo vars
pub type LexicalRef {
  ThisRef
  ActiveFuncRef
  HomeObjectRef
  NewTargetRef
}

// order must match interp/call.setup_frame
pub const all_lexical_refs = [
  ThisRef,
  ActiveFuncRef,
  HomeObjectRef,
  NewTargetRef,
]

pub type LexicalSlots {
  OwnedLexicalSlots(base: Int)
  // what a finished template keeps of its owned slots when its code reads
  // none of them, or only this
  TrimmedLexicalSlots(base: Int, keeps_this: Bool)
  CapturedLexicalSlots(
    this: Option(Int),
    active_func: Option(Int),
    home_object: Option(Int),
    new_target: Option(Int),
  )
  NoLexicalSlots
}

pub const owned_lexical_slot_count = 4

pub fn captured_slots(
  this this: Option(Int),
  active_func active_func: Option(Int),
  home_object home_object: Option(Int),
  new_target new_target: Option(Int),
) -> LexicalSlots {
  case this, active_func, home_object, new_target {
    None, None, None, None -> NoLexicalSlots
    _, _, _, _ ->
      CapturedLexicalSlots(this:, active_func:, home_object:, new_target:)
  }
}

pub fn slot_of(slots: LexicalSlots, ref: LexicalRef) -> Option(Int) {
  case slots {
    NoLexicalSlots -> None
    OwnedLexicalSlots(base) -> Some(base + ref_offset(ref))
    TrimmedLexicalSlots(base:, keeps_this:) ->
      case ref, keeps_this {
        ThisRef, True -> Some(base)
        _, _ -> None
      }
    CapturedLexicalSlots(this:, active_func:, home_object:, new_target:) ->
      case ref {
        ThisRef -> this
        ActiveFuncRef -> active_func
        HomeObjectRef -> home_object
        NewTargetRef -> new_target
      }
  }
}

pub fn map_slots(slots: LexicalSlots, f: fn(Int) -> Int) -> LexicalSlots {
  case slots {
    NoLexicalSlots -> NoLexicalSlots
    OwnedLexicalSlots(base) -> OwnedLexicalSlots(f(base))
    TrimmedLexicalSlots(base:, keeps_this:) ->
      TrimmedLexicalSlots(base: f(base), keeps_this:)
    CapturedLexicalSlots(this:, active_func:, home_object:, new_target:) ->
      CapturedLexicalSlots(
        this: option.map(this, f),
        active_func: option.map(active_func, f),
        home_object: option.map(home_object, f),
        new_target: option.map(new_target, f),
      )
  }
}

/// how many slots of a frame are the function's own
pub fn owned_slot_count(slots: LexicalSlots) -> Int {
  case slots {
    OwnedLexicalSlots(..) -> owned_lexical_slot_count
    TrimmedLexicalSlots(keeps_this: True, ..) -> 1
    TrimmedLexicalSlots(keeps_this: False, ..)
    | CapturedLexicalSlots(..)
    | NoLexicalSlots -> 0
  }
}

/// where a slot went once the frame was trimmed
pub fn trimmed_slot(slots: LexicalSlots, slot: Int) -> Int {
  case slots {
    TrimmedLexicalSlots(base:, keeps_this: True) if slot > base ->
      slot - owned_lexical_slot_count + 1
    TrimmedLexicalSlots(base:, keeps_this: False) if slot > base ->
      slot - owned_lexical_slot_count
    _ -> slot
  }
}

pub fn ref_offset(ref: LexicalRef) -> Int {
  case ref {
    ThisRef -> 0
    ActiveFuncRef -> 1
    HomeObjectRef -> 2
    NewTargetRef -> 3
  }
}

pub type LexicalRefs {
  LexicalRefs(
    this: Bool,
    active_func: Bool,
    home_object: Bool,
    new_target: Bool,
  )
}

pub const no_lexical_refs =
  LexicalRefs(
    this: False,
    active_func: False,
    home_object: False,
    new_target: False,
  )

pub const every_lexical_ref =
  LexicalRefs(
    this: True,
    active_func: True,
    home_object: True,
    new_target: True,
  )

pub fn refs_or(a: LexicalRefs, b: LexicalRefs) -> LexicalRefs {
  LexicalRefs(
    this: a.this || b.this,
    active_func: a.active_func || b.active_func,
    home_object: a.home_object || b.home_object,
    new_target: a.new_target || b.new_target,
  )
}

pub fn refs_and(a: LexicalRefs, b: LexicalRefs) -> LexicalRefs {
  LexicalRefs(
    this: a.this && b.this,
    active_func: a.active_func && b.active_func,
    home_object: a.home_object && b.home_object,
    new_target: a.new_target && b.new_target,
  )
}

pub fn refs_present(d: Dict(LexicalRef, a)) -> LexicalRefs {
  LexicalRefs(
    this: dict.has_key(d, ThisRef),
    active_func: dict.has_key(d, ActiveFuncRef),
    home_object: dict.has_key(d, HomeObjectRef),
    new_target: dict.has_key(d, NewTargetRef),
  )
}

pub fn refs_get(refs: LexicalRefs, ref: LexicalRef) -> Bool {
  case ref {
    ThisRef -> refs.this
    ActiveFuncRef -> refs.active_func
    HomeObjectRef -> refs.home_object
    NewTargetRef -> refs.new_target
  }
}

pub fn refs_with(refs: LexicalRefs, ref: LexicalRef) -> LexicalRefs {
  case ref {
    ThisRef -> LexicalRefs(..refs, this: True)
    ActiveFuncRef -> LexicalRefs(..refs, active_func: True)
    HomeObjectRef -> LexicalRefs(..refs, home_object: True)
    NewTargetRef -> LexicalRefs(..refs, new_target: True)
  }
}

// numbers each kept ref with consecutive slots from `from`, in setup_frame order
pub fn number_refs(
  from from: Int,
  keep keep: fn(LexicalRef) -> Bool,
) -> Dict(LexicalRef, Int) {
  let #(numbered, _next) = {
    use #(numbered, next) as acc, ref <- list.fold(all_lexical_refs, #(
      dict.new(),
      from,
    ))
    case keep(ref) {
      True -> #(dict.insert(numbered, ref, next), next + 1)
      False -> acc
    }
  }
  numbered
}

// §19.2.1.1 eval syntax legality derives from this
pub type CodeKind {
  ScriptCode
  FunctionCode
  MethodCode
  DerivedCtorCode
  FieldInitCode
}

pub fn new_target_allowed(kind: CodeKind) -> Bool {
  case kind {
    ScriptCode -> False
    FunctionCode | MethodCode | DerivedCtorCode | FieldInitCode -> True
  }
}

pub fn super_prop_allowed(kind: CodeKind) -> Bool {
  case kind {
    ScriptCode | FunctionCode -> False
    MethodCode | DerivedCtorCode | FieldInitCode -> True
  }
}

pub fn super_call_allowed(kind: CodeKind) -> Bool {
  case kind {
    DerivedCtorCode -> True
    ScriptCode | FunctionCode | MethodCode | FieldInitCode -> False
  }
}

pub fn arguments_allowed(kind: CodeKind) -> Bool {
  case kind {
    FieldInitCode -> False
    ScriptCode | FunctionCode | MethodCode | DerivedCtorCode -> True
  }
}
