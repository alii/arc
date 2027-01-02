//// one-letter constructor families: K* JsValKind (what classify gives),
//// J* JsNum (the number cases inside KNum), S* Cell (what a handle holds);
//// mk_* builds the JsVal each K* case reads back, mk_object(h) <-> KHandle(h)

import arc/bytecode/error_kind.{type ErrorKind}
import arc/bytecode/key.{type PropertyKey}
import arc/bytecode/symbol.{type SymbolId}
import arc/host_hooks.{type ConsoleLevel, type HostHooks}
import arc/internal/ordered_entries.{type OrderedEntries}
import arc/internal/tree_array.{type TreeArray}
import arc/internal/tuple_array.{type TupleArray}
import arc/rt/arena.{type Arena}
import arc/rt/bytecode.{
  type CallView, type EnvTuple, type FnFlags, type FuncTemplate, type ParkedAt,
  type TryFrame,
}
import arc/rt/integrity.{type Integrity}
import arc/rt/intl_data.{
  type BoundGetterService, type ConstructibleService, type DateTimePattern,
  type IntlData, type IntlService,
}
import arc/rt/prop_map.{type PropMap}
import arc/rt/temporal_data.{type TemporalData}
import arc/rt/wire
import arc/time_zone
import gleam/dict.{type Dict}
import gleam/option.{type Option}
import gleam/set.{type Set}
import glintl/date_time

pub type JsVal =
  wire.JsVal

pub type JsNum {
  JInt(Int)
  JFloat(Float)
  JNan
  JPosInf
  JNegInf
}

/// a reference to a cell, which is its id as the arena has it, and the JsVal of
/// an object. Ids start far above every integer that is a number in JS
pub type Handle

@external(erlang, "gleam_stdlib", "identity")
pub fn handle_id(h: Handle) -> Int

@external(erlang, "gleam_stdlib", "identity")
pub fn handle_at(id: Int) -> Handle

pub type JsValKind {
  KUndef
  KNull
  KBool(Bool)
  KNum(JsNum)
  KStr(String)
  KBig(Int)
  KSym(SymbolId)
  KHandle(Handle)
  KTdz
}

@external(erlang, "arc_rt_val_ffi", "classify")
pub fn classify(v: JsVal) -> JsValKind

@external(erlang, "arc_rt_val_ffi", "mk_undefined")
pub fn mk_undefined() -> JsVal

// dense-array hole marker, not a js value
@external(erlang, "arc_rt_val_ffi", "mk_hole")
pub fn mk_hole() -> JsVal

// nested array literal marker, not a js value
@external(erlang, "arc_rt_val_ffi", "mk_array_lit")
pub fn mk_array_lit(elems: List(JsVal)) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_null")
pub fn mk_null() -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_bool")
pub fn mk_bool(b: Bool) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_number")
pub fn mk_number(n: JsNum) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_int")
pub fn mk_int(n: Int) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_string")
pub fn mk_string(s: String) -> JsVal

/// the string that a property key is to a program
pub fn mk_key(key: PropertyKey) -> JsVal {
  case key {
    key.Index(n) -> mk_digits(n)
    _ -> mk_string(key.to_text(key))
  }
}

// digits are ascii, which mk_string would have to look for
@external(erlang, "erlang", "integer_to_binary")
fn mk_digits(n: Int) -> JsVal

/// for text just built with `<>`. That leaves room to append more, which a
/// short string is smaller without
@external(erlang, "arc_rt_val_ffi", "mk_built_string")
pub fn mk_built_string(s: String) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_bigint")
pub fn mk_bigint(n: Int) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_symbol")
pub fn mk_symbol(id: SymbolId) -> JsVal

@external(erlang, "gleam_stdlib", "identity")
pub fn mk_object(h: Handle) -> JsVal

@external(erlang, "arc_rt_val_ffi", "mk_tdz")
pub fn mk_tdz() -> JsVal

pub type ToPrimHint {
  HintDefault
  HintString
  HintNumber
}

pub type NumberKind {
  Int8Kind
  Uint8Kind
  Uint8ClampedKind
  Int16Kind
  Uint16Kind
  Int32Kind
  Uint32Kind
  Float16Kind
  Float32Kind
  Float64Kind
}

pub type BigIntKind {
  BigInt64Kind
  BigUint64Kind
}

pub type TypedArrayKind {
  NumKind(NumberKind)
  BigKind(BigIntKind)
}

pub type ViewNumElement {
  ViewInt8
  ViewUint8
  ViewInt16
  ViewUint16
  ViewInt32
  ViewUint32
  ViewFloat16
  ViewFloat32
  ViewFloat64
}

pub type ViewBigElement {
  ViewBigInt64
  ViewBigUint64
}

pub type ViewElementType {
  ViewNum(ViewNumElement)
  ViewBig(ViewBigElement)
}

pub type BufferStorage {
  Detached(max_byte_length: Option(Int))
  Bytes(bytes: BitArray, max_byte_length: Option(Int))
  // a big buffer becomes a tree of pieces once an element is written, so a
  // write copies one piece and not the whole buffer
  Chunked(
    pieces: TreeArray(BufferBlock),
    byte_length: Int,
    max_byte_length: Option(Int),
    // the block that was last written in the tree, or -1 - it if that is in pieces
    written: Int,
    // the piece with this number, which is newer than in the tree, unless the
    // number is negative
    last_at: Int,
    last: BufferPiece,
  )
  Immutable(bytes: BitArray)
  Shared(block: SharedBlock, max_byte_length: Option(Int))
}

// see arc_rt_buffer_ffi
pub type BufferBlock

pub type BufferPiece

pub type SharedBlock {
  // seen by one agent so far, and held as Bytes or Chunked
  LocalBlock(held: BufferStorage)
  // byte_length is only a lower bound when growable
  OwnerBlock(owner: SabOwner, byte_length: Int)
}

pub type SabOwner

pub type WaiterRef

pub type CompiledCode

pub type DirectEntry {
  DirectEntry(code: CompiledCode, arity: Int, takes_this: Bool)
}

// what matching a pattern takes, as the regexp ffi makes it
pub type RegExpProgram

/// what a matcher reads for halves of surrogate pairs, as it can't read them
pub type Reading {
  /// there are none to read
  AsItIs
  /// a codepoint for each half, also of a pair
  Units
  /// a codepoint for each half by itself
  Halves
}

/// the last long string that a regexp ran on, with the text that the matcher read,
/// which is known to be well formed. If that isn't the string's own, `places` tells
/// where in the one something in the other is, see arc_rt_wtf8_ffi:stand_ins
pub type SeenSubject {
  SeenSubject(value: JsVal, reading: Reading, text: String, places: BitArray)
}

pub fn no_subject() -> SeenSubject {
  SeenSubject(value: mk_string(""), reading: AsItIs, text: "", places: <<>>)
}

pub type GroupNames {
  NoGroupNames
  // each name once, in order, with the numbers of the groups that have it, and
  // the shape of an object with those for its keys if it can have one
  GroupNames(names: List(#(PropertyKey, List(Int))), shape: Option(HeldShape))
}

pub type CompiledRegExp {
  // until its first match
  NotCompiled
  CompiledRegExp(
    program: RegExpProgram,
    group_count: Int,
    names: GroupNames,
    global: Bool,
    sticky: Bool,
    has_indices: Bool,
  )
}

pub type Property {
  DataProperty(
    value: JsVal,
    writable: Bool,
    enumerable: Bool,
    configurable: Bool,
    seq: Int,
  )
  AccessorProperty(
    get: Option(JsVal),
    set: Option(JsVal),
    enumerable: Bool,
    configurable: Bool,
    seq: Int,
  )
}

// writable, enumerable, configurable all false
pub fn frozen_property(value: JsVal, seq: Int) -> Property {
  DataProperty(
    value:,
    writable: False,
    enumerable: False,
    configurable: False,
    seq:,
  )
}

// writable, enumerable, configurable all true
pub fn plain_property(value: JsVal, seq: Int) -> Property {
  DataProperty(
    value:,
    writable: True,
    enumerable: True,
    configurable: True,
    seq:,
  )
}

// §18 builtin data property: writable, not enumerable, configurable
pub fn builtin_property(value: JsVal, seq: Int) -> Property {
  DataProperty(
    value:,
    writable: True,
    enumerable: False,
    configurable: True,
    seq:,
  )
}

pub fn prop_seq(prop: Property) -> Int {
  case prop {
    DataProperty(seq:, ..) | AccessorProperty(seq:, ..) -> seq
  }
}

pub fn prop_enumerable(prop: Property) -> Bool {
  case prop {
    DataProperty(enumerable: e, ..) | AccessorProperty(enumerable: e, ..) -> e
  }
}

pub fn prop_configurable(prop: Property) -> Bool {
  case prop {
    DataProperty(configurable: c, ..) | AccessorProperty(configurable: c, ..) ->
      c
  }
}

pub type ParsedDesc {
  ParsedDesc(
    value: Option(JsVal),
    get: Option(JsVal),
    set: Option(JsVal),
    writable: Option(Bool),
    enumerable: Option(Bool),
    configurable: Option(Bool),
  )
}

pub type JsElements {
  NoElements
  Dense(TreeArray(JsVal))
  /// dense, with element 0 at `offset`. Every slot before that is a hole
  Shifted(offset: Int, slots: TreeArray(JsVal))
  Sparse(Dict(Int, JsVal))
}

pub type FnBirth {
  BirthPending(prototype_parent: Option(Handle))
  BirthSettled
}

// one term for all the values samevaluezero calls the same
pub type MapKey

@external(erlang, "arc_rt_val_ffi", "map_key")
pub fn js_to_map_key(v: JsVal) -> MapKey

@external(erlang, "arc_rt_val_ffi", "map_key_value")
pub fn map_key_to_js(key: MapKey) -> JsVal

pub type ArrayIterKind {
  ArrayIterKeys
  ArrayIterValues
  ArrayIterEntries
}

pub type MapIterKind {
  MapIterKeys
  MapIterValues
  MapIterEntries
}

pub type SetIterKind {
  SetIterValues
  SetIterEntries
}

pub type MethodInstallKind {
  InstallMethod
  InstallGetter
  InstallSetter
}

// new tokens: prototype methods are <Type><Method>, statics end in Static
pub type NativeToken {
  // of use while the promise is pending and has been resolved that many times
  PromiseResolveFn(promise: Handle, turn: Int)
  PromiseRejectFn(promise: Handle, turn: Int)
  AsyncGenResume(gen: Handle, is_throw: Bool, kind: AsyncGenResumeKind)
  ObjectN(ObjectNative)
  FunctionN(FunctionNative)
  ErrorN(ErrorNative)
  DateN(DateNative)
  RegExpN(RegExpNative)
  ArrayBufferN(ArrayBufferNative)
  TypedArrayN(TypedArrayNative)
  DataViewN(DataViewNative)
  AtomicsN(AtomicsNative)
  ProxyN(ProxyNative)
  ReturnThis
  PromiseN(PromiseNative)
  IteratorN(IteratorNative)
  GeneratorN(GeneratorNative)
  MapN(MapNative)
  SetN(SetNative)
  WeakN(WeakNative)
  ArrayN(ArrayNative)
  StringN(StringNative)
  NumberN(NumberNative)
  BooleanN(BooleanNative)
  SymbolN(SymbolNative)
  BigIntN(BigIntNative)
  MathN(MathNative)
  JsonN(JsonNative)
  ReflectN(ReflectNative)
  ConsoleN(ConsoleNative)
  GlobalN(GlobalNative)
  HostFn(id: Int)
  Test262N(Test262Native)
  IntlN(IntlNative)
  TemporalN(TemporalNative)
  DisposableStackN(DisposableStackNative)
  FinalizationRegistryN(FinalizationRegistryNative)
  WeakRefN(WeakRefNative)
  ShadowRealmN(ShadowRealmNative)
}

pub type WeakRefNative {
  WeakRefConstructor
  WeakRefPrototypeDeref
}

pub type FinalizationRegistryNative {
  FinalizationRegistryConstructor
  FinalizationRegistryPrototypeRegister
  FinalizationRegistryPrototypeUnregister
}

// target and unregister_token are weak (untraced), held is strong
pub type Registration {
  Registration(target: JsVal, held: JsVal, unregister_token: Option(JsVal))
}

pub type DisposableStackNative {
  DisposableStackConstructor(proto: Handle)
  DisposableStackPrototypeDispose
  DisposableStackPrototypeUse
  DisposableStackPrototypeAdopt
  DisposableStackPrototypeDefer
  DisposableStackPrototypeMove(proto: Handle)
  DisposableStackDisposedGetter
  AsyncDisposableStackConstructor(proto: Handle)
  AsyncDisposableStackPrototypeDisposeAsync
  AsyncDisposableStackPrototypeUse
  AsyncDisposableStackPrototypeAdopt
  AsyncDisposableStackPrototypeDefer
  AsyncDisposableStackPrototypeMove(proto: Handle)
  AsyncDisposableStackDisposedGetter
  AsyncDisposeContinue(
    remaining: List(DisposeResource),
    pending: Option(JsVal),
    resolve: JsVal,
    reject: JsVal,
    is_reject: Bool,
  )
}

pub type DisposeResource {
  MethodDispose(value: JsVal, method: JsVal)
  DisposeCallback(callback: JsVal, args: List(JsVal))
  AsyncFallbackDispose(value: JsVal, method: JsVal)
  NullDispose
}

pub type DisposableState {
  Pending(capability: Handle)
  Disposed
}

pub type Test262Native {
  Test262EvalScript(realm: Handle)
  Test262CreateRealm(realm: Handle)
  Test262Gc
}

pub type ShadowRealmNative {
  ShadowRealmConstructor(proto: Handle)
  ShadowRealmEvaluate(realm: Handle)
  ShadowRealmImportValue(realm: Handle)
  WrappedFunctionCall(
    target: Handle,
    caller_realm: Handle,
    target_realm: Handle,
  )
}

pub type PromiseNative {
  PromiseConstructor
  PromiseThen
  PromiseCatch
  PromiseFinally
  PromiseResolveStatic
  PromiseRejectStatic
  PromiseAllStatic
  PromiseRaceStatic
  PromiseAllSettledStatic
  PromiseAnyStatic
  PromiseTryStatic
  PromiseWithResolversStatic
  PromiseAllKeyedStatic
  PromiseAllSettledKeyedStatic
  PromiseCapabilityExecutor(resolve_box: Handle, reject_box: Handle)
  PromiseAllResolveElement(
    index: Int,
    remaining: Handle,
    values: Handle,
    already_called: Handle,
    resolve: JsVal,
  )
  PromiseAllSettledElement(
    fulfilled: Bool,
    index: Int,
    remaining: Handle,
    values: Handle,
    already_called: Handle,
    resolve: JsVal,
  )
  PromiseAnyRejectElement(
    index: Int,
    remaining: Handle,
    errors: Handle,
    already_called: Handle,
    reject: JsVal,
  )
  PromiseKeyedElement(
    kind: PromiseKeyedKind,
    index: Int,
    remaining: Handle,
    keys: Handle,
    values: Handle,
    already_called: Handle,
    resolve: JsVal,
  )
  PromiseFinallyFn(rejecting: Bool, on_finally: JsVal, constructor: JsVal)
  PromiseFinallyValueThunk(value: JsVal)
  PromiseFinallyThrower(reason: JsVal)
}

pub type PromiseKeyedKind {
  KeyedValue
  KeyedFulfilled
  KeyedRejected
}

pub type IteratorNative {
  AsyncFromSyncNext
  AsyncFromSyncReturn
  AsyncFromSyncThrow
  AsyncFromSyncUnwrap(done: Bool)
  AsyncFromSyncClose(sync_iter: Handle)
  IteratorConstructor
  IteratorFrom
  IteratorZip
  IteratorZipKeyed
  IteratorConcat
  IteratorPrototypeToArray
  IteratorPrototypeForEach
  IteratorPrototypeReduce
  IteratorPrototypeSome
  IteratorPrototypeEvery
  IteratorPrototypeFind
  IteratorPrototypeMap
  IteratorPrototypeFilter
  IteratorPrototypeTake
  IteratorPrototypeDrop
  IteratorPrototypeFlatMap
  IteratorPrototypeChunks
  IteratorPrototypeWindows
  IteratorPrototypeIncludes
  IteratorPrototypeJoin
  IteratorPrototypeDispose
  AsyncIteratorPrototypeAsyncDispose
  IteratorHelperNext
  IteratorHelperReturn
  WrapForValidIteratorNext
  WrapForValidIteratorReturn
  IteratorProtoGetToStringTag
  IteratorProtoSetToStringTag
  IteratorProtoGetConstructor
  IteratorProtoSetConstructor
  ArrayIteratorNext
  MapIteratorNext
  SetIteratorNext
  StringIteratorNext
  RegExpStringIteratorNext
}

pub type GeneratorNative {
  GeneratorNext
  GeneratorReturn
  GeneratorThrow
  AsyncGeneratorNext
  AsyncGeneratorReturn
  AsyncGeneratorThrow
  GeneratorFunctionCtor(realm: Handle)
  AsyncGeneratorFunctionCtor(realm: Handle)
  AsyncFunctionCtor(realm: Handle)
}

pub type ObjectNative {
  ObjectConstructor
  ObjectGetOwnPropertyDescriptor
  ObjectDefineProperty
  ObjectDefineProperties
  ObjectGetOwnPropertyNames
  ObjectKeys
  ObjectValues
  ObjectEntries
  ObjectCreate
  ObjectAssign
  ObjectIs
  ObjectHasOwn
  ObjectGetPrototypeOf
  ObjectSetPrototypeOf
  ObjectFreeze
  ObjectIsFrozen
  ObjectIsExtensible
  ObjectPreventExtensions
  ObjectPrototypeHasOwnProperty
  ObjectPrototypePropertyIsEnumerable
  ObjectPrototypeToString
  ObjectPrototypeValueOf
  ObjectFromEntries
  ObjectSeal
  ObjectIsSealed
  ObjectGetOwnPropertyDescriptors
  ObjectGetOwnPropertySymbols
  ObjectPrototypeIsPrototypeOf
  ObjectPrototypeToLocaleString
  ObjectGroupBy
  ObjectPrototypeDefineGetter
  ObjectPrototypeDefineSetter
  ObjectPrototypeLookupGetter
  ObjectPrototypeLookupSetter
  ObjectPrototypeProtoGetter
  ObjectPrototypeProtoSetter
}

pub type FunctionNative {
  FunctionConstructor(realm: Handle)
  FunctionApply
  FunctionBind
  FunctionCall
  FunctionToString
  FunctionHasInstance
  FunctionPrototypeCall
  ThrowTypeErrorFn
}

pub type ErrorNative {
  ErrorConstructor(proto: Handle)
  AggregateErrorConstructor(proto: Handle)
  SuppressedErrorConstructor(proto: Handle)
  ErrorPrototypeToString
  ErrorCaptureStackTrace
  ErrorStackGetter
  ErrorStackSetter(realm: Handle)
  ErrorIsError
}

pub type DateNative {
  DateConstructor
  DateNow
  DateParse
  DateUTC
  DatePrototypeValueOf
  DatePrototypeGetTime
  DatePrototypeGetTimezoneOffset
  DatePrototypeGetFullYear
  DatePrototypeGetUTCFullYear
  DatePrototypeGetMonth
  DatePrototypeGetUTCMonth
  DatePrototypeGetDate
  DatePrototypeGetUTCDate
  DatePrototypeGetDay
  DatePrototypeGetUTCDay
  DatePrototypeGetHours
  DatePrototypeGetUTCHours
  DatePrototypeGetMinutes
  DatePrototypeGetUTCMinutes
  DatePrototypeGetSeconds
  DatePrototypeGetUTCSeconds
  DatePrototypeGetMilliseconds
  DatePrototypeGetUTCMilliseconds
  DatePrototypeSetTime
  DatePrototypeSetMilliseconds
  DatePrototypeSetUTCMilliseconds
  DatePrototypeSetSeconds
  DatePrototypeSetUTCSeconds
  DatePrototypeSetMinutes
  DatePrototypeSetUTCMinutes
  DatePrototypeSetHours
  DatePrototypeSetUTCHours
  DatePrototypeSetDate
  DatePrototypeSetUTCDate
  DatePrototypeSetMonth
  DatePrototypeSetUTCMonth
  DatePrototypeSetFullYear
  DatePrototypeSetUTCFullYear
  DatePrototypeGetYear
  DatePrototypeSetYear
  DatePrototypeToString
  DatePrototypeToDateString
  DatePrototypeToTimeString
  DatePrototypeToISOString
  DatePrototypeToUTCString
  DatePrototypeToLocaleString
  DatePrototypeToLocaleDateString
  DatePrototypeToLocaleTimeString
  DatePrototypeToJSON
  DatePrototypeSymbolToPrimitive
}

pub type RegExpFlag {
  HasIndicesFlag
  GlobalFlag
  IgnoreCaseFlag
  MultilineFlag
  DotAllFlag
  UnicodeFlag
  UnicodeSetsFlag
  StickyFlag
}

pub type LegacyStatic {
  LegacyInput
  LegacyLastMatch
  LegacyLastParen
  LegacyLeftContext
  LegacyRightContext
  LegacyParen1
  LegacyParen2
  LegacyParen3
  LegacyParen4
  LegacyParen5
  LegacyParen6
  LegacyParen7
  LegacyParen8
  LegacyParen9
}

/// where one run of a regexp matched, in bytes; a group that took no part starts
/// at -1
pub type Match {
  Match(whole: #(Int, Int), groups: List(#(Int, Int)))
  NoMatch
}

/// the last match in a realm, which `RegExp.$1` and the like are read from
pub type LegacyStatics {
  LegacyStatics(
    // the id of the RegExp they are read from
    constructor: Int,
    input: String,
    subject: String,
    found: Match,
    // those of other realms, by the same id. Theirs are empty
    others: Dict(Int, LegacyStatics),
  )
}

pub fn no_legacy_statics(constructor: Int) -> LegacyStatics {
  LegacyStatics(
    constructor:,
    input: "",
    subject: "",
    found: NoMatch,
    others: dict.new(),
  )
}

/// what a realm remembers about its regexps
pub type RegExpMemo {
  RegExpMemo(
    untouched: Option(UntouchedProto),
    // what a literal makes, by its pattern and flags, for those that have run
    made: Dict(#(String, String), Cell),
  )
}

pub fn new_regexp_memo() -> RegExpMemo {
  RegExpMemo(untouched: option.None, made: dict.new())
}

/// RegExp.prototype as it was when exec and the getters of flags were still its
/// own, and whether what it has under symbols was too
pub type UntouchedProto {
  UntouchedProto(cell: Cell, symbols: Bool)
}

pub type RegExpNative {
  RegExpConstructor(memo: RegExpMemo)
  RegExpLegacyGetter(ctor: Handle, which: LegacyStatic)
  RegExpLegacyInputSetter(ctor: Handle)
  RegExpEscape
  RegExpPrototypeExec
  RegExpPrototypeTest
  RegExpPrototypeToString
  RegExpPrototypeCompile
  RegExpGetSource
  RegExpGetFlags
  RegExpGetFlag(flag: RegExpFlag)
  RegExpSymbolMatch
  RegExpSymbolMatchAll
  RegExpSymbolReplace
  RegExpSymbolSearch
  RegExpSymbolSplit
}

pub type ArrayBufferNative {
  ArrayBufferConstructor
  ArrayBufferIsView
  ArrayBufferGetByteLength
  ArrayBufferGetDetached
  ArrayBufferGetMaxByteLength
  ArrayBufferGetResizable
  ArrayBufferSlice
  ArrayBufferResize
  ArrayBufferTransfer
  ArrayBufferTransferToFixedLength
  ArrayBufferGetImmutable
  ArrayBufferSliceToImmutable
  ArrayBufferTransferToImmutable
  ArrayBufferDetach262
  SharedArrayBufferConstructor
  SharedArrayBufferGetByteLength
  SharedArrayBufferGrow
  SharedArrayBufferGetGrowable
  SharedArrayBufferGetMaxByteLength
  SharedArrayBufferSlice
}

pub type TypedArrayNative {
  TypedArrayIntrinsicConstructor
  TypedArrayConstructor(kind: TypedArrayKind)
  TypedArrayFrom
  TypedArrayOf
  TypedArrayGetBuffer
  TypedArrayGetByteLength
  TypedArrayGetByteOffset
  TypedArrayGetLength
  TypedArrayGetToStringTag
  TypedArrayPrototypeAt
  TypedArrayPrototypeCopyWithin
  TypedArrayPrototypeEntries
  TypedArrayPrototypeEvery
  TypedArrayPrototypeFill
  TypedArrayPrototypeFilter
  TypedArrayPrototypeFind
  TypedArrayPrototypeFindIndex
  TypedArrayPrototypeFindLast
  TypedArrayPrototypeFindLastIndex
  TypedArrayPrototypeForEach
  TypedArrayPrototypeIncludes
  TypedArrayPrototypeIndexOf
  TypedArrayPrototypeJoin
  TypedArrayPrototypeKeys
  TypedArrayPrototypeLastIndexOf
  TypedArrayPrototypeMap
  TypedArrayPrototypeReduce
  TypedArrayPrototypeReduceRight
  TypedArrayPrototypeReverse
  TypedArrayPrototypeSet
  TypedArrayPrototypeSlice
  TypedArrayPrototypeSome
  TypedArrayPrototypeSort
  TypedArrayPrototypeSubarray
  TypedArrayPrototypeToLocaleString
  TypedArrayPrototypeToReversed
  TypedArrayPrototypeToSorted
  TypedArrayPrototypeValues
  TypedArrayPrototypeWith
  Uint8ArrayPrototypeToBase64
  Uint8ArrayPrototypeToHex
  Uint8ArrayPrototypeSetFromBase64
  Uint8ArrayPrototypeSetFromHex
  Uint8ArrayFromBase64
  Uint8ArrayFromHex
}

pub type DataViewNative {
  DataViewConstructor
  DataViewGetBuffer
  DataViewGetByteLength
  DataViewGetByteOffset
  DataViewGet(element: ViewElementType)
  DataViewSet(element: ViewElementType)
}

pub type AtomicsNative {
  AtomicsAdd
  AtomicsAnd
  AtomicsCompareExchange
  AtomicsExchange
  AtomicsIsLockFree
  AtomicsLoad
  AtomicsNotify
  AtomicsOr
  AtomicsPause
  AtomicsStore
  AtomicsSub
  AtomicsWait
  AtomicsWaitAsync
  AtomicsXor
}

pub type ProxyNative {
  ProxyConstructor
  ProxyRevocable
  ProxyRevoke(proxy: Handle)
}

pub type MathNative {
  MathAbs
  MathAcos
  MathAcosh
  MathAsin
  MathAsinh
  MathAtan
  MathAtan2
  MathAtanh
  MathCbrt
  MathCeil
  MathClz32
  MathCos
  MathCosh
  MathExp
  MathExpm1
  MathFloor
  MathFround
  MathF16round
  MathHypot
  MathImul
  MathLog
  MathLog10
  MathLog1p
  MathLog2
  MathMax
  MathMin
  MathPow
  MathRandom
  MathRound
  MathSign
  MathSin
  MathSinh
  MathSqrt
  MathSumPrecise
  MathTan
  MathTanh
  MathTrunc
}

pub type JsonNative {
  JsonParse(realm: Handle)
  JsonStringify(realm: Handle)
  JsonRawJson(realm: Handle)
  JsonIsRawJson(realm: Handle)
}

pub type ReflectNative {
  ReflectApply
  ReflectConstruct
  ReflectDefineProperty
  ReflectDeleteProperty
  ReflectGet
  ReflectGetOwnPropertyDescriptor
  ReflectGetPrototypeOf
  ReflectHas
  ReflectIsExtensible
  ReflectOwnKeys
  ReflectPreventExtensions
  ReflectSet
  ReflectSetPrototypeOf
}

pub type ConsoleNative {
  ConsolePrint(level: ConsoleLevel)
}

pub type GlobalNative {
  GlobalEval(realm: Handle)
  GlobalParseInt
  GlobalParseFloat
  GlobalIsNaN
  GlobalIsFinite
  GlobalEncodeUri
  GlobalEncodeUriComponent
  GlobalDecodeUri
  GlobalDecodeUriComponent
  GlobalEscape
  GlobalUnescape
}

pub fn typed_array_name(kind: TypedArrayKind) -> String {
  case kind {
    NumKind(Int8Kind) -> "Int8Array"
    NumKind(Uint8Kind) -> "Uint8Array"
    NumKind(Uint8ClampedKind) -> "Uint8ClampedArray"
    NumKind(Int16Kind) -> "Int16Array"
    NumKind(Uint16Kind) -> "Uint16Array"
    NumKind(Int32Kind) -> "Int32Array"
    NumKind(Uint32Kind) -> "Uint32Array"
    NumKind(Float16Kind) -> "Float16Array"
    NumKind(Float32Kind) -> "Float32Array"
    NumKind(Float64Kind) -> "Float64Array"
    BigKind(BigInt64Kind) -> "BigInt64Array"
    BigKind(BigUint64Kind) -> "BigUint64Array"
  }
}

pub const all_typed_array_kinds = [
  NumKind(Int8Kind),
  NumKind(Uint8Kind),
  NumKind(Uint8ClampedKind),
  NumKind(Int16Kind),
  NumKind(Uint16Kind),
  NumKind(Int32Kind),
  NumKind(Uint32Kind),
  NumKind(Float16Kind),
  NumKind(Float32Kind),
  NumKind(Float64Kind),
  BigKind(BigInt64Kind),
  BigKind(BigUint64Kind),
]

pub type MapNative {
  MapConstructor
  MapGroupBy
  MapGet
  MapSet
  MapHas
  MapDelete
  MapClear
  MapForEach
  MapGetSize
  MapKeys
  MapValues
  MapEntries
  MapGetOrInsert
  MapGetOrInsertComputed
}

pub type SetNative {
  SetConstructor
  SetAdd
  SetHas
  SetDelete
  SetClear
  SetForEach
  SetGetSize
  SetValues
  SetEntries
  SetUnion
  SetIntersection
  SetDifference
  SetSymmetricDifference
  SetIsSubsetOf
  SetIsSupersetOf
  SetIsDisjointFrom
}

pub type WeakNative {
  WeakMapConstructor
  WeakMapGet
  WeakMapSet
  WeakMapHas
  WeakMapDelete
  WeakMapGetOrInsert
  WeakMapGetOrInsertComputed
  WeakSetConstructor
  WeakSetAdd
  WeakSetHas
  WeakSetDelete
}

pub type FromAsyncContext {
  FromAsyncContext(
    iter: JsVal,
    next_method: JsVal,
    map_fn: Option(JsVal),
    this_arg: JsVal,
    target: JsVal,
    k: Int,
    resolve: JsVal,
    reject: JsVal,
  )
}

pub type FromAsyncLikeContext {
  FromAsyncLikeContext(
    items: JsVal,
    map_fn: Option(JsVal),
    this_arg: JsVal,
    target: JsVal,
    k: Int,
    len: Int,
    resolve: JsVal,
    reject: JsVal,
  )
}

pub type ArrayNative {
  ArrayConstructor
  ArrayIsArray
  ArrayFrom
  ArrayFromAsync
  ArrayFromAsyncOnNext(ctx: FromAsyncContext)
  ArrayFromAsyncOnMapped(ctx: FromAsyncContext)
  ArrayFromAsyncCloseReject(iter: JsVal, reject: JsVal)
  ArrayFromAsyncRejectWith(error: JsVal, reject: JsVal)
  ArrayFromAsyncLikeOnValue(ctx: FromAsyncLikeContext)
  ArrayFromAsyncLikeOnMapped(ctx: FromAsyncLikeContext)
  ArrayOf
  ArrayPrototypeJoin
  ArrayPrototypePush
  ArrayPrototypePop
  ArrayPrototypeShift
  ArrayPrototypeUnshift
  ArrayPrototypeSlice
  ArrayPrototypeConcat
  ArrayPrototypeReverse
  ArrayPrototypeFill
  ArrayPrototypeAt
  ArrayPrototypeIndexOf
  ArrayPrototypeLastIndexOf
  ArrayPrototypeIncludes
  ArrayPrototypeForEach
  ArrayPrototypeMap
  ArrayPrototypeFilter
  ArrayPrototypeReduce
  ArrayPrototypeReduceRight
  ArrayPrototypeEvery
  ArrayPrototypeSome
  ArrayPrototypeFind
  ArrayPrototypeFindIndex
  ArrayPrototypeFindLast
  ArrayPrototypeFindLastIndex
  ArrayPrototypeSort
  ArrayPrototypeSplice
  ArrayPrototypeFlat
  ArrayPrototypeFlatMap
  ArrayPrototypeCopyWithin
  ArrayPrototypeToSpliced
  ArrayPrototypeWith
  ArrayPrototypeToSorted
  ArrayPrototypeToReversed
  ArrayPrototypeToString
  ArrayPrototypeToLocaleString
  ArrayPrototypeKeys
  ArrayPrototypeValues
  ArrayPrototypeEntries
}

pub type StringNative {
  StringConstructor
  StringPrototypeSymbolIterator
  StringPrototypeCharAt
  StringPrototypeCharCodeAt
  StringPrototypeIndexOf
  StringPrototypeLastIndexOf
  StringPrototypeIncludes
  StringPrototypeStartsWith
  StringPrototypeEndsWith
  StringPrototypeSlice
  StringPrototypeSubstring
  StringPrototypeToLowerCase
  StringPrototypeToUpperCase
  StringPrototypeToLocaleLowerCase
  StringPrototypeToLocaleUpperCase
  StringPrototypeTrim
  StringPrototypeTrimStart
  StringPrototypeTrimEnd
  StringPrototypeSplit
  StringPrototypeConcat
  StringPrototypeToString
  StringPrototypeValueOf
  StringPrototypeRepeat
  StringPrototypePadStart
  StringPrototypePadEnd
  StringPrototypeAt
  StringPrototypeCodePointAt
  StringPrototypeNormalize
  StringPrototypeMatch
  StringPrototypeSearch
  StringPrototypeReplace
  StringPrototypeReplaceAll
  StringPrototypeSubstr
  StringPrototypeLocaleCompare
  StringPrototypeMatchAll
  StringPrototypeIsWellFormed
  StringPrototypeToWellFormed
  StringPrototypeAnchor
  StringPrototypeBig
  StringPrototypeBlink
  StringPrototypeBold
  StringPrototypeFixed
  StringPrototypeFontcolor
  StringPrototypeFontsize
  StringPrototypeItalics
  StringPrototypeLink
  StringPrototypeSmall
  StringPrototypeStrike
  StringPrototypeSub
  StringPrototypeSup
  StringRaw
  StringFromCharCode
  StringFromCodePoint
}

pub type NumberNative {
  NumberConstructor
  NumberIsNaN
  NumberIsFinite
  NumberIsInteger
  NumberIsSafeInteger
  NumberPrototypeValueOf
  NumberPrototypeToString
  NumberPrototypeToFixed
  NumberPrototypeToPrecision
  NumberPrototypeToExponential
  NumberPrototypeToLocaleString
}

pub type BooleanNative {
  BooleanConstructor
  BooleanPrototypeValueOf
  BooleanPrototypeToString
}

pub type SymbolNative {
  SymbolConstructor
  SymbolFor
  SymbolKeyFor
  SymbolToString
  SymbolValueOf
  SymbolToPrimitive
  SymbolDescriptionGetter
}

pub type BigIntNative {
  BigIntGlobal
  BigIntAsIntN
  BigIntAsUintN
  BigIntPrototypeToString
  BigIntPrototypeToLocaleString
  BigIntPrototypeValueOf
}

pub type IntlNative {
  IntlGetCanonicalLocales
  IntlSupportedValuesOf
  IntlConstructor(service: ConstructibleService, proto: Handle)
  IntlSupportedLocalesOf
  IntlResolvedOptions(service: IntlService)
  IntlBoundGetter(service: BoundGetterService)
  IntlBoundMethod(service: BoundGetterService, target: Handle)
  IntlMethod(service: IntlService, method: IntlMethodName)
  IntlHostOverride(which: IntlHostOverrideName)
  IntlSegmenterSegment(segments_proto: Handle)
  IntlSegmentsIterator(iter_proto: Handle)
  IntlLocaleGetter(name: LocaleGetterName)
  IntlLocaleMethod(method: LocaleMethodName, proto: Handle)
}

pub type IntlMethodName {
  IntlFormat
  IntlFormatToParts
  IntlFormatRange
  IntlFormatRangeToParts
  IntlSelect
  IntlSelectRange
  IntlOf
  IntlSegmentIteratorNext
  IntlSegmentsContaining
}

pub type IntlHostOverrideName {
  NumberToLocaleString
  BigIntToLocaleString
  StringLocaleCompare
  StringToLocaleLowerCase
  StringToLocaleUpperCase
  DateToLocaleString
  DateToLocaleDateString
  DateToLocaleTimeString
  TemporalDurationToLocaleString
}

pub type LocaleGetterName {
  LocaleBaseName
  LocaleCalendar
  LocaleCaseFirst
  LocaleCollation
  LocaleFirstDayOfWeek
  LocaleHourCycle
  LocaleNumeric
  LocaleNumberingSystem
  LocaleLanguage
  LocaleScript
  LocaleRegion
  LocaleVariants
}

pub type LocaleMethodName {
  LocaleToString
  LocaleMaximize
  LocaleMinimize
  LocaleGetCalendars
  LocaleGetCollations
  LocaleGetHourCycles
  LocaleGetNumberingSystems
  LocaleGetTimeZones
  LocaleGetTextInfo
  LocaleGetWeekInfo
}

pub type TemporalNative {
  TemporalInstantCtor(protos: TemporalProtos)
  TemporalInstantStatic(name: InstantStaticName, protos: TemporalProtos)
  TemporalInstantGetter(getter: InstantGetterName)
  TemporalInstantMethod(method: InstantMethodName, protos: TemporalProtos)
  TemporalNowFn(name: TemporalNowName, protos: TemporalProtos)
  TemporalPlainDateTimeCtor(protos: TemporalProtos)
  TemporalPlainDateTimeStatic(name: TemporalStaticName, protos: TemporalProtos)
  TemporalPlainDateTimeGetter(getter: TemporalDateTimeGetter)
  TemporalPlainDateTimeMethod(
    method: PlainDateTimeMethod,
    protos: TemporalProtos,
  )
  TemporalPlainTimeCtor(protos: TemporalProtos)
  TemporalPlainTimeStatic(name: TemporalStaticName, protos: TemporalProtos)
  TemporalPlainTimeGetter(getter: TemporalTimeGetter)
  TemporalPlainTimeMethod(method: PlainTimeMethod, protos: TemporalProtos)
  TemporalDurationCtor(protos: TemporalProtos)
  TemporalDurationStatic(name: TemporalStaticName, protos: TemporalProtos)
  TemporalDurationGetter(getter: TemporalDurationGetter)
  TemporalDurationMethod(method: DurationMethod, protos: TemporalProtos)
  TemporalPlainDateCtor(protos: TemporalProtos)
  TemporalPlainDateStatic(name: TemporalStaticName, protos: TemporalProtos)
  TemporalPlainDateGetter(getter: TemporalDateGetter)
  TemporalPlainDateMethod(method: PlainDateMethod, protos: TemporalProtos)
  TemporalPlainYearMonthCtor(protos: TemporalProtos)
  TemporalPlainYearMonthStatic(name: TemporalStaticName, protos: TemporalProtos)
  TemporalPlainYearMonthGetter(getter: TemporalYearMonthGetter)
  TemporalPlainYearMonthMethod(
    method: PlainYearMonthMethod,
    protos: TemporalProtos,
  )
  TemporalPlainMonthDayCtor(protos: TemporalProtos)
  TemporalPlainMonthDayStatic(protos: TemporalProtos)
  TemporalPlainMonthDayGetter(getter: TemporalMonthDayGetter)
  TemporalPlainMonthDayMethod(
    method: PlainMonthDayMethod,
    protos: TemporalProtos,
  )
  TemporalZonedDateTimeCtor(protos: TemporalProtos)
  TemporalZonedDateTimeStatic(name: TemporalStaticName, protos: TemporalProtos)
  TemporalZonedDateTimeGetter(getter: TemporalZonedGetter)
  TemporalZonedDateTimeMethod(
    method: ZonedDateTimeMethod,
    protos: TemporalProtos,
  )
}

pub type TemporalZonedGetter {
  ZonedTimeZoneId
  ZonedEpochMilliseconds
  ZonedEpochNanoseconds
  ZonedOffsetNanoseconds
  ZonedOffset
  ZonedHoursInDay
  ZonedDate(TemporalDateGetter)
  ZonedTime(TemporalTimeGetter)
}

pub type ZonedDateTimeMethod {
  ZonedDateTimeWithTimeZone
  ZonedDateTimeWithCalendar
  ZonedDateTimeWithPlainTime
  ZonedDateTimeWith
  ZonedDateTimeAdd
  ZonedDateTimeSubtract
  ZonedDateTimeUntil
  ZonedDateTimeSince
  ZonedDateTimeRound
  ZonedDateTimeEquals
  ZonedDateTimeToString
  ZonedDateTimeToLocaleString
  ZonedDateTimeToJson
  ZonedDateTimeValueOf
  ZonedDateTimeStartOfDay
  ZonedDateTimeGetTimeZoneTransition
  ZonedDateTimeToInstant
  ZonedDateTimeToPlainDate
  ZonedDateTimeToPlainTime
  ZonedDateTimeToPlainDateTime
}

pub type TemporalYearMonthGetter {
  YearMonthCalendarId
  YearMonthEra
  YearMonthEraYear
  YearMonthYear
  YearMonthMonth
  YearMonthMonthCode
  YearMonthDaysInYear
  YearMonthDaysInMonth
  YearMonthMonthsInYear
  YearMonthInLeapYear
}

pub type TemporalMonthDayGetter {
  MonthDayCalendarId
  MonthDayMonthCode
  MonthDayDay
}

pub type PlainYearMonthMethod {
  PlainYearMonthWith
  PlainYearMonthAdd
  PlainYearMonthSubtract
  PlainYearMonthUntil
  PlainYearMonthSince
  PlainYearMonthEquals
  PlainYearMonthToString
  PlainYearMonthToLocaleString
  PlainYearMonthToJson
  PlainYearMonthValueOf
  PlainYearMonthToPlainDate
}

pub type PlainMonthDayMethod {
  PlainMonthDayWith
  PlainMonthDayEquals
  PlainMonthDayToString
  PlainMonthDayToLocaleString
  PlainMonthDayToJson
  PlainMonthDayValueOf
  PlainMonthDayToPlainDate
}

pub type PlainDateMethod {
  PlainDateToPlainYearMonth
  PlainDateToPlainMonthDay
  PlainDateToPlainDateTime
  PlainDateToZonedDateTime
  PlainDateAdd
  PlainDateSubtract
  PlainDateWith
  PlainDateWithCalendar
  PlainDateUntil
  PlainDateSince
  PlainDateEquals
  PlainDateToString
  PlainDateToLocaleString
  PlainDateToJson
  PlainDateValueOf
}

pub type PlainTimeMethod {
  PlainTimeAdd
  PlainTimeSubtract
  PlainTimeWith
  PlainTimeUntil
  PlainTimeSince
  PlainTimeRound
  PlainTimeEquals
  PlainTimeToString
  PlainTimeToLocaleString
  PlainTimeToJson
  PlainTimeValueOf
}

pub type TemporalProtos {
  TemporalProtos(
    plain_date: Handle,
    plain_time: Handle,
    plain_date_time: Handle,
    plain_year_month: Handle,
    plain_month_day: Handle,
    duration: Handle,
    instant: Handle,
    zoned_date_time: Handle,
  )
}

pub type TemporalDurationGetter {
  DurationYears
  DurationMonths
  DurationWeeks
  DurationDays
  DurationHours
  DurationMinutes
  DurationSeconds
  DurationMilliseconds
  DurationMicroseconds
  DurationNanoseconds
  DurationSign
  DurationBlank
}

pub type DurationMethod {
  DurationWith
  DurationNegated
  DurationAbs
  DurationAdd
  DurationSubtract
  DurationRound
  DurationTotal
  DurationToString
  DurationToJson
  DurationToLocaleString
  DurationValueOf
}

pub type TemporalStaticName {
  FromStatic
  CompareStatic
}

pub type TemporalDateGetter {
  DateCalendarId
  DateEra
  DateEraYear
  DateYear
  DateMonth
  DateMonthCode
  DateDay
  DateDayOfWeek
  DateDayOfYear
  DateWeekOfYear
  DateYearOfWeek
  DateDaysInWeek
  DateDaysInMonth
  DateDaysInYear
  DateMonthsInYear
  DateInLeapYear
}

pub type TemporalTimeGetter {
  TimeHour
  TimeMinute
  TimeSecond
  TimeMillisecond
  TimeMicrosecond
  TimeNanosecond
}

pub type TemporalDateTimeGetter {
  DateTimeDate(TemporalDateGetter)
  DateTimeTime(TemporalTimeGetter)
}

pub type PlainDateTimeMethod {
  PlainDateTimeWith
  PlainDateTimeWithPlainTime
  PlainDateTimeWithCalendar
  PlainDateTimeAdd
  PlainDateTimeSubtract
  PlainDateTimeUntil
  PlainDateTimeSince
  PlainDateTimeRound
  PlainDateTimeEquals
  PlainDateTimeToString
  PlainDateTimeToLocaleString
  PlainDateTimeToJson
  PlainDateTimeValueOf
  PlainDateTimeToPlainDate
  PlainDateTimeToPlainTime
  PlainDateTimeToZonedDateTime
}

pub type InstantStaticName {
  InstantFrom
  InstantFromEpochMilliseconds
  InstantFromEpochNanoseconds
  InstantCompare
}

pub type InstantGetterName {
  InstantEpochMilliseconds
  InstantEpochNanoseconds
}

pub type InstantMethodName {
  InstantAdd
  InstantSubtract
  InstantUntil
  InstantSince
  InstantRound
  InstantEquals
  InstantToString
  InstantToLocaleString
  InstantToJson
  InstantValueOf
  InstantToZonedDateTimeIso
}

pub type TemporalNowName {
  NowInstant
  NowTimeZoneId
  NowPlainDateISO
  NowPlainTimeISO
  NowPlainDateTimeISO
  NowZonedDateTimeISO
}

pub type AsyncGenResumeKind {
  AwaitingReturnKind
  ReturnUnwindKind
}

pub type IteratorRecord {
  IteratorRecord(iterator: JsVal, next_method: JsVal)
}

// how what matchAll gives finds the next match
pub type MatchAllStep {
  // from this byte offset, with a regexp that nobody can get at. Ahead are the next
  // matches from there on, as far as they are known
  MatchFrom(offset: Int, matcher: Cell, ahead: List(Match))
  // by calling the matcher's exec
  MatchByExec(matcher: Handle, global: Bool, unicode: Bool)
  MatchesDone
}

pub type IteratorHelperKind {
  HelperMap(func: JsVal)
  HelperFilter(func: JsVal)
  HelperTake(remaining: Int)
  HelperDrop(remaining: Int)
  HelperFlatMap(func: JsVal, inner: Option(IteratorRecord))
  HelperChunks(size: Int)
  HelperWindows(size: Int, undersized: Undersized, buffer: List(JsVal))
}

pub type Undersized {
  OnlyFull
  AllowPartial
}

pub type ZipMode {
  ZipShortest
  ZipLongest
  ZipStrict
}

pub type ZipMember {
  ZipOpen(record: IteratorRecord, padding: JsVal)
  ZipExhausted(padding: JsVal)
}

pub type ConcatItem {
  ConcatItem(open_method: JsVal, iterable: JsVal)
}

pub type HelperBody {
  ClassicHelper(
    kind: IteratorHelperKind,
    underlying: IteratorRecord,
    counter: Int,
  )
  ZipHelper(
    members: List(ZipMember),
    mode: ZipMode,
    keys: Option(List(PropertyKey)),
  )
  ConcatHelper(remaining: List(ConcatItem), inner: Option(IteratorRecord))
}

pub type ObjKind {
  Ordinary
  // a realm's global object, plain but writes bump the store's global_epoch
  GlobalObj
  // an ordinary object that calls go straight past, once it is known what they
  // find through it. A write makes it Ordinary again, see arc_rt_callees_ffi
  WatchedObj
  ArrayObj(length: Int)
  ArgumentsObj(length: Int, mapped: Option(List(Handle)))
  // the string itself, which keeps its index
  StringObj(value: JsVal)
  NumberObj(value: JsNum)
  BooleanObj(value: Bool)
  BigIntObj(value: Int)
  SymbolObj(value: SymbolId)
  CompiledFn(
    code: CompiledCode,
    home_object: Option(Handle),
    flags: FnFlags,
    fields_init: Option(Handle),
    direct_entry: Option(DirectEntry),
    name: String,
    length: Int,
    birth: FnBirth,
  )
  BytecodeFn(
    template: FuncTemplate,
    env: EnvTuple,
    home_object: Option(Handle),
    fields_init: Option(Handle),
    unit: Unit,
    birth: FnBirth,
  )
  // one that can't construct starts with no props: length and name turn into them
  // the first time something needs them there
  NativeFn(
    token: NativeToken,
    name: String,
    length: Int,
    constructible: Bool,
    birth: FnBirth,
  )
  // length and the target's name are fixed when bound; they turn into props
  // the first time something needs them there
  BoundFn(
    target: Handle,
    bound_this: JsVal,
    bound_args: List(JsVal),
    length: JsVal,
    target_name: String,
    birth: FnBirth,
  )
  HostObj(payload: HostTerm)
  ErrorObj(stack: ErrorStack)
  MapObj(entries: OrderedEntries(MapKey, JsVal))
  SetObj(entries: OrderedEntries(MapKey, JsVal))
  // the keys are objects and symbols that aren't registered
  WeakMapObj(entries: Dict(JsVal, JsVal))
  WeakSetObj(entries: Dict(JsVal, Nil))
  // a whole number of ms since 1970, or NaN
  DateObj(time: JsVal)
  RegExpObj(source: String, flags: String, compiled: CompiledRegExp)
  ArrayBufferObj(storage: BufferStorage)
  TypedArrayObj(
    buffer: Handle,
    elem_kind: TypedArrayKind,
    byte_offset: Int,
    // None = length-tracking over a resizable buffer
    length: Option(Int),
  )
  // byte_length None = auto-tracking
  DataViewObj(buffer: Handle, byte_offset: Int, byte_length: Option(Int))
  RawJsonObj(raw: String)
  ModuleNamespace(exports: Dict(String, Handle))
  ProxyObj(target: Handle, handler: Handle, revoked: Bool)
  ArrayIterator(target: Handle, index: Int, kind: ArrayIterKind)
  MapIterator(target: Handle, index: Int, kind: MapIterKind)
  SetIterator(target: Handle, index: Int, kind: SetIterKind)
  StringIterator(source: String, index: Int)
  RegExpStringIterator(subject: JsVal, step: MatchAllStep)
  PromiseObj(state: PromiseState, is_handled: Bool)
  GeneratorObj(body: GeneratorBody)
  AsyncGeneratorObj(data: Handle)
  AsyncFromSyncIterator(sync_rec: Handle)
  IteratorHelperObj(gen_state: GeneratorState, body: HelperBody)
  WrapForValidIteratorObj(record: IteratorRecord)
  IntlObj(data: IntlData, bound: Option(Handle))
  TemporalObj(data: TemporalData)
  DisposableStackObj(async: Bool, state: DisposableState)
  FinalizationRegistryObj(callback: JsVal, registrations: List(Registration))
  // weak: gc does not trace target
  WeakRefObj(target: Option(JsVal))
  ShadowRealmObj(realm: Handle)
  // a realm, which lives as long as one of its functions or something else that
  // names it. For the running one the agent's `realm` is newer
  RealmObj(realm: Realm)
}

pub type Cell {
  SObject(
    kind: ObjKind,
    proto: Option(Handle),
    props: PropMap(Property),
    // where an array, an arguments object and a plain object have what is called by a
    // number, while it is as an assignment makes it. With other attributes, or on an
    // object of another kind, it is in props
    elements: JsElements,
    extensible: Integrity,
  )
  SBox(value: JsVal)
  SAsyncGen(
    state: AsyncGenState,
    resume: Resume,
    front: List(AsyncGenRequest),
    back: List(AsyncGenRequest),
  )
  SAsyncContext(resume: Resume, promise: Handle)
  SDisposeCapability(resources: List(DisposeResource))
  SGather(
    kind: GatherKind,
    promise: Handle,
    remaining: Int,
    values: TreeArray(JsVal),
  )
  // an object whose properties are all plain, or as Object.freeze and its like
  // leave plain ones. The heap keeps one in fewer words, see arc_rt_layout.hrl,
  // and cell_get gives this
  SShapedObject(shape: HeldShape, proto: Option(Handle), slots: ShapeSlots)
  // an extensible array with no properties but its items, as long as those are.
  // The heap keeps every such array this way, and cell_get gives an SObject
  SArray(items: TreeArray(JsVal), proto: Option(Handle))
  // a BytecodeFn nothing has changed since it was made, unless it was born with
  // a prototype. All but these fields follow from them
  SClosure(
    template: FuncTemplate,
    env: EnvTuple,
    home_object: Option(Handle),
    unit: Unit,
  )
  // an arguments object nothing but its elements has changed in since it was
  // made. callee is undefined when it is not to be told (§10.4.4.6)
  SArguments(items: TreeArray(JsVal), callee: JsVal, shared: RealmShared)
  // a generator without properties of its own. The heap keeps every such one
  // this way, and cell_get gives an SObject
  SGenerator(proto: Handle, body: GeneratorBody)
  // an extensible promise with no properties that no thenable is settling. The heap
  // keeps every such promise this way, and cell_get gives an SObject
  SPromise(stage: PromiseStage, proto: Option(Handle), held: PromiseHeld)
  // an extensible typed array of a fixed length, and an ArrayBuffer with its bytes in
  // one piece and no maximum length, without properties of their own. The heap keeps
  // every such one this way, and cell_get gives an SObject
  STypedArray(
    buffer: Handle,
    elem_kind: TypedArrayKind,
    byte_offset: Int,
    length: Int,
    proto: Handle,
  )
  SBuffer(bytes: BitArray, proto: Handle)
}

pub type PromiseStage {
  StagePending
  StageFulfilled
  StageRejected
  // rejected, and something reacts to it
  StageCaught
}

/// the reactions to a promise that is pending, and what any other came to
pub type PromiseHeld

// extensible ordinary-shaped cell with no symbol props or elements
pub fn plain_object(
  kind: ObjKind,
  proto: Option(Handle),
  props: PropMap(Property),
) -> Cell {
  SObject(
    kind:,
    proto:,
    props:,
    elements: NoElements,
    extensible: integrity.True,
  )
}

/// the values of an object with a shape, for rt/obj's functions alone
pub type ShapeSlots

/// which slot each name has, filed under the key's id. No two names in one
/// shape share an id: an object that needs both leaves its shape
pub type ShapeOffsets =
  Dict(Int, #(PropertyKey, Int))

/// what an object holds of its shape: the id, and the offsets so that reads
/// skip the table. That of an object that is frozen, sealed or takes no new
/// property says so as well, and its shape is another. Take it from the table or
/// from another object, since a new one would be the object's own to keep
pub type HeldShape

/// for a shape that objects can grow from
@external(erlang, "arc_rt_obj_ffi", "held_shape")
pub fn held_shape(id: Int, offsets: ShapeOffsets) -> HeldShape

// one that no object has may be at rest, and then `held` and the steps to it have
// its id alone, see arc_rt_shapes_ffi
pub type ShapeDesc {
  ShapeDesc(
    slot_count: Int,
    held: HeldShape,
    transitions: Dict(ShapeStep, HeldShape),
    // the one added last comes first, so the rest of the list is the list of
    // the shape this one came from
    keys: List(PropertyKey),
    // whether an object that gets all of it gets this shape. Private names
    // stay behind, and __proto__ may be a setter
    copies: Bool,
    // kept from the first time that an object of this shape has its keys listed
    names: Option(ListedNames),
  )
}

/// a tuple of the keys that are names, as strings, see arc_rt_copying_ffi
pub type ListedNames

// what a shape files a transition under: a key, or what an object is locked to
pub type ShapeStep

// the properties a prototype had when none of them was an index
pub type IndexMemo

// what of a prototype chain gets in the way of a plain named write
pub type WriteMemo

// droppable cache, not a gc root; see arc_rt_call_ic_ffi
pub type IcEntry {
  IcRead(key: PropertyKey, offsets: Dict(Int, Int))
  IcCall(
    key: PropertyKey,
    ways: Dict(IcCallMatch, IcCallWay),
    shaped: Dict(Int, IcShapedWays),
  )
  IcInit(from: Int, to: Int, blank: Cell, chain: List(#(Int, Cell)))
  // the shaped cell an object literal fills its slots into
  IcLiteral(blank: Cell)
  IcGlobal(key: PropertyKey, epoch: Int, value: JsVal, refills: Int)
  IcOff
}

// bare {chain, callee, kind} tuple as arc_rt_call_ic_ffi ic_fill builds it
type IcCallWay =
  #(List(#(Int, Cell)), Handle, ObjKind)

// a bare map of proto id to IcCallWay, or {offset, callee, kind} when the
// shape holds the key itself
pub type IcShapedWays

// shaped receivers key by shape id then proto id in IcCall.shaped
pub type IcCallMatch {
  IcPlain(proto_id: Int)
  IcOwn(id: Int)
  IcPrim(wrapper: Int, proto_id: Int)
}

pub type ReactionHandler {
  Handler(fun: JsVal)
  IdentityPassThrough
  ThrowerPassThrough
  GatherValue(into: Handle, index: Int)
  GatherReason(into: Handle, index: Int)
}

pub type GatherKind {
  GatherValues
  GatherOutcomes
  GatherErrors
}

/// made by async.reaction, which picks the smallest that will do
pub type PromiseReaction {
  PromiseReaction(
    on_fulfill: ReactionHandler,
    on_reject: ReactionHandler,
    child_resolve: JsVal,
    child_reject: JsVal,
    // async context mapping when the reaction was made
    snapshot: JsVal,
  )
  // the others were made under no async context. This one settles child with what fun
  // makes of the value, or rejects it
  ThenReaction(fun: JsVal, child: JsVal)
  // the same for a promise that is rejected
  CatchReaction(fun: JsVal, child: JsVal)
  // runs fun and then hands the outcome on to child (§27.2.5.3)
  FinallyReaction(fun: JsVal, child: JsVal)
  // what comes of what such a fun gave: unless that is a promise that was rejected,
  // value fulfills child or is the reason to reject it
  AfterwardsReaction(fulfills: Bool, value: JsVal, child: JsVal)
  // hands the outcome on to target, which is a promise or a coroutine
  PassReaction(target: JsVal)
  // tells a gather cell about the promise at index
  GatherReaction(into: Handle, index: Int)
  // gives a `for await` in the coroutine context its next value, or says that there
  // are no more
  LoopReaction(context: Handle, done: Bool, snapshot: JsVal)
  // does that a turn later with a value of a sync iterator (§27.1.6.4). Closes that
  // iterator if the value rejects, unless it was the last
  LoopValueReaction(
    context: Handle,
    done: Bool,
    iterator: JsVal,
    snapshot: JsVal,
  )
}

/// what a coroutine waits for in a `for await`, where that isn't a promise some code
/// can tell from others. Its place is that of the value an await has
pub type LoopWait {
  // the next value of an async generator, whose cell this is
  LoopAsks(generator: Handle)
  // what a sync iterator gave. iterator is the record it is stepped by
  LoopValue(done: Bool, value: JsVal, iterator: JsVal)
  // stepping that iterator threw
  LoopThrew(reason: JsVal)
}

/// what the loop gets for it, in the place of an iterator's result object
pub type LoopStep {
  LoopStep(done: Bool, value: JsVal)
}

pub type PromiseState {
  // turn counts the thenables it was resolved with
  PromisePending(reactions: List(PromiseReaction), turn: Int)
  PromiseFulfilled(JsVal)
  PromiseRejected(JsVal)
}

pub type Job {
  FulfilledJob(reaction: PromiseReaction, value: JsVal)
  RejectedJob(reaction: PromiseReaction, reason: JsVal)
  ResolveThenableJob(
    thenable: JsVal,
    then_fn: JsVal,
    resolve: JsVal,
    reject: JsVal,
    snapshot: JsVal,
  )
  // a promise of the engine's own as the thenable
  AdoptJob(promise: Handle, by: Handle, then_fn: JsVal, snapshot: JsVal)
  // value as the outcome of a promise nobody else sees, which child was resolved
  // with and hears of a job later
  RelayJob(fulfills: Bool, value: JsVal, child: Handle, then_fn: JsVal)
  // for a registration in a FinalizationRegistry whose target is gone
  CleanupJob(callback: JsVal, held: JsVal)
  // the jobs of all the promises that promise waits for, which have been fulfilled
  // with values: one right after the other in the queue and with none of the
  // program's code in between
  GatherJob(kind: GatherKind, promise: Handle, values: TreeArray(JsVal))
  // a call of its own, for queueMicrotask
  CallJob(callback: JsVal, snapshot: JsVal)
  HostJob(run: fn(Agent) -> Agent)
}

pub type GeneratorCompletion {
  GenNext
  GenReturn
  GenThrow
}

pub type GeneratorState {
  GenSuspendedStart
  GenSuspendedYield
  GenExecuting
  GenCompleted
}

pub type AsyncGenState {
  AsyncGenSuspendedStart
  AsyncGenSuspendedYield
  AsyncGenExecuting
  AsyncGenAwaitingReturn
  AsyncGenCompleted
}

pub type AsyncGenRequest {
  AsyncGenRequest(completion: GeneratorCompletion, value: JsVal, promise: JsVal)
  // next() from a `for await`, with the coroutine the loop is in to tell
  LoopRequest(context: Handle, snapshot: JsVal)
}

// aot coroutine body compiled to a resumable state machine
pub type StateMachine

// the state machine's saved locals tuple
pub type Locals

/// how to go on with the body of a generator or async function that waits
pub type Resume {
  ResumeCompiled(machine: StateMachine, resume_point: Int, locals: Locals)
  SuspendedFrame(
    template: FuncTemplate,
    pc: Int,
    locals: TupleArray(JsVal),
    stack: List(JsVal),
    try_stack: List(TryFrame),
    parked: ParkedAt,
    call_args: List(JsVal),
    unit: Unit,
  )
}

pub type GeneratorBody {
  BodyWaits(resume: Resume)
  BodyRuns
  BodyEnded
}

pub type Step {
  StepReturn(JsVal)
  StepThrow(JsVal)
  StepYield(value: JsVal, resume: Resume)
  // §27.5.3.8 yield* gives the result of another iterator as it got it
  StepHandOn(result: JsVal, resume: Resume)
  StepAwait(value: JsVal, resume: Resume)
}

pub type JobQueue

@external(erlang, "arc_rt_job_queue_ffi", "job_queue_new")
pub fn job_queue_new() -> JobQueue

@external(erlang, "arc_rt_job_queue_ffi", "job_queue_push")
pub fn job_queue_push(queue: JobQueue, item: Job) -> JobQueue

@external(erlang, "arc_rt_job_queue_ffi", "job_queue_pop")
pub fn job_queue_pop(queue: JobQueue) -> Option(#(Job, JobQueue))

@external(erlang, "arc_rt_job_queue_ffi", "job_queue_to_list")
pub fn job_queue_to_list(queue: JobQueue) -> List(Job)

// every job queued since job_queue_aged, in no order and maybe with older ones
@external(erlang, "arc_rt_job_queue_ffi", "job_queue_fresh")
pub fn job_queue_fresh(queue: JobQueue) -> List(Job)

@external(erlang, "arc_rt_job_queue_ffi", "job_queue_aged")
pub fn job_queue_aged(queue: JobQueue) -> JobQueue

pub type BuiltinPair {
  BuiltinPair(
    prototype: Handle,
    constructor: Handle,
    // Some(prototype), which every instance points at
    as_proto: Option(Handle),
  )
}

pub fn builtin_pair(
  prototype prototype: Handle,
  constructor constructor: Handle,
) -> BuiltinPair {
  BuiltinPair(prototype:, constructor:, as_proto: option.Some(prototype))
}

pub type TypedArrays {
  TypedArrays(by_kind: Dict(TypedArrayKind, BuiltinPair))
}

pub type LexicalGlobal {
  Let(JsVal)
  Const(JsVal)
}

pub fn lexical_global_value(g: LexicalGlobal) -> JsVal {
  case g {
    Let(v) | Const(v) -> v
  }
}

pub fn lexical_global_with_value(g: LexicalGlobal, v: JsVal) -> LexicalGlobal {
  case g {
    Let(_) -> Let(v)
    Const(_) -> Const(v)
  }
}

pub type Realm {
  Realm(
    object: BuiltinPair,
    function: BuiltinPair,
    array: BuiltinPair,
    string: BuiltinPair,
    number: BuiltinPair,
    boolean: BuiltinPair,
    symbol: BuiltinPair,
    bigint: BuiltinPair,
    error: BuiltinPair,
    type_error: BuiltinPair,
    reference_error: BuiltinPair,
    range_error: BuiltinPair,
    syntax_error: BuiltinPair,
    eval_error: BuiltinPair,
    uri_error: BuiltinPair,
    aggregate_error: BuiltinPair,
    map: BuiltinPair,
    set: BuiltinPair,
    weak_map: BuiltinPair,
    weak_set: BuiltinPair,
    weak_ref: BuiltinPair,
    finalization_registry: BuiltinPair,
    date: BuiltinPair,
    regexp: BuiltinPair,
    promise: BuiltinPair,
    proxy: BuiltinPair,
    array_buffer: BuiltinPair,
    data_view: BuiltinPair,
    typed_arrays: TypedArrays,
    math: Handle,
    json: Handle,
    reflect: Handle,
    console: Handle,
    atomics: Handle,
    iterator_proto: Handle,
    array_iter_proto: Handle,
    string_iter_proto: Handle,
    map_iter_proto: Handle,
    set_iter_proto: Handle,
    async_iterator_proto: Handle,
    async_from_sync_proto: Handle,
    iterator: BuiltinPair,
    iterator_helper_proto: Handle,
    wrap_for_valid_proto: Handle,
    generator: BuiltinPair,
    generator_fn: BuiltinPair,
    async_fn: BuiltinPair,
    async_gen: BuiltinPair,
    throw_type_error: Handle,
    global_object: Handle,
    // fields above are abi (arc_rt_layout.hrl), append only
    shared_array_buffer: BuiltinPair,
    // the cell that this record is in
    id: Handle,
    lexical_globals: PropMap(LexicalGlobal),
    suppressed_error: BuiltinPair,
    shared: RealmShared,
    regexp_string_iter_proto: Handle,
    template_objects: Dict(TemplateSite, Handle),
  )
}

/// one run of some source in a realm. Built once, so that its frames and closures
/// all point at it
pub type Unit {
  Unit(id: Int, realm: Handle, shared: RealmShared)
}

// built once per realm, so that the cells made most often all point at these
pub type RealmShared {
  RealmShared(
    object_proto: Option(Handle),
    array_proto: Option(Handle),
    function_proto: Option(Handle),
    async_proto: Option(Handle),
    constructor_birth: FnBirth,
    // %Array.prototype.values% and %ThrowTypeError%, for arguments objects
    array_values: JsVal,
    throw_type_error: JsVal,
    promise_proto: Option(Handle),
    map_proto: Option(Handle),
    set_proto: Option(Handle),
    // the lastIndex of a new regexp
    regexp_props: PropMap(Property),
  )
}

pub fn unset_realm() -> Realm {
  let h = handle_at(-1)
  let p = builtin_pair(prototype: h, constructor: h)
  Realm(
    object: p,
    function: p,
    array: p,
    string: p,
    number: p,
    boolean: p,
    symbol: p,
    bigint: p,
    error: p,
    type_error: p,
    reference_error: p,
    range_error: p,
    syntax_error: p,
    eval_error: p,
    uri_error: p,
    aggregate_error: p,
    map: p,
    set: p,
    weak_map: p,
    weak_set: p,
    weak_ref: p,
    finalization_registry: p,
    date: p,
    regexp: p,
    promise: p,
    proxy: p,
    array_buffer: p,
    data_view: p,
    typed_arrays: TypedArrays(by_kind: dict.new()),
    math: h,
    json: h,
    reflect: h,
    console: h,
    atomics: h,
    iterator_proto: h,
    array_iter_proto: h,
    string_iter_proto: h,
    map_iter_proto: h,
    set_iter_proto: h,
    async_iterator_proto: h,
    async_from_sync_proto: h,
    iterator: p,
    iterator_helper_proto: h,
    wrap_for_valid_proto: h,
    generator: p,
    generator_fn: p,
    async_fn: p,
    async_gen: p,
    throw_type_error: h,
    global_object: h,
    shared_array_buffer: p,
    id: h,
    lexical_globals: prop_map.new(),
    suppressed_error: p,
    shared: RealmShared(
      object_proto: option.None,
      array_proto: option.None,
      function_proto: option.None,
      async_proto: option.None,
      constructor_birth: BirthPending(option.None),
      array_values: mk_undefined(),
      throw_type_error: mk_undefined(),
      promise_proto: option.None,
      map_proto: option.None,
      set_proto: option.None,
      regexp_props: prop_map.new(),
    ),
    regexp_string_iter_proto: h,
    template_objects: dict.new(),
  )
}

pub type EvalKind {
  IndirectEval
  DynamicFunction
  ScriptEval
  /// like IndirectEval, for text that came from somewhere
  OriginEval(origin: UnitOrigin)
  /// gives a function with these parameters, whose body is the text
  FunctionBody(origin: UnitOrigin, parameters: List(String))
}

/// a tagged template in the source, which has one object of strings
pub type TemplateSite {
  UnitSite(unit_id: Int, site: Int)
  /// in a module that was compiled ahead
  ModuleSite(module: String, site: Int)
}

/// where a unit of code came from: what stack traces call it and its first line,
/// and what a host's import hook is told is asking for a module
pub type UnitOrigin {
  UnitOrigin(name: String, first_line: Int, referrer: String)
}

/// what stack traces call code that an eval or Function made from text
pub const eval_unit_name = "<anonymous>"

// late-bound upcalls seeded by builtins.seed_ops and interp entry
pub type GenStep {
  Yields(JsVal)
  /// the result of an iterator that it yields from, whose done was false
  HandsOn(result: JsVal)
  Ends(JsVal)
}

/// the last value first, their number, and the step after them if that wasn't another value
pub type GenTaken {
  GenTaken(values: List(JsVal), count: Int, end: Option(GenStep))
}

pub type JsOps {
  JsOps(
    get_prop: fn(Agent, JsVal, PropertyKey) -> #(JsVal, Agent),
    call: fn(Agent, JsVal, JsVal, List(JsVal)) -> #(JsVal, Agent),
    to_object: fn(Agent, JsVal) -> #(Handle, Agent),
    new_error: fn(Agent, ErrorKind, String) -> #(JsVal, Agent),
    eval_hook: fn(Agent, String, EvalKind) -> #(JsVal, Agent),
    // the cell is an SClosure
    call_bytecode: fn(Agent, Handle, Cell, JsVal, List(JsVal)) ->
      #(JsVal, Agent),
    prepare_call: fn(Agent, Handle, Cell, JsVal) ->
      fn(Agent, List(JsVal)) -> #(JsVal, Agent),
    // what the comparator in the cell would sort the items into, where none of the
    // program's code can tell that it is not called
    sorted: fn(Agent, Cell, List(JsVal)) -> Option(List(JsVal)),
    settle: fn(Agent, Handle) -> #(CallView, Agent),
    construct_bytecode: fn(Agent, Handle, List(JsVal), JsVal) ->
      #(Handle, Agent),
    resume_frame: fn(Agent, Resume, #(Int, JsVal)) -> #(Step, Agent),
    // the whole turn of an async function, by its context's id, resume and
    // promise and the value its await ended with. None if that takes the long way
    resume_async: fn(Agent, Handle, Resume, Handle, JsVal) -> Option(Agent),
    // the same for the body of the async generator with that cell, which is asked for
    // something and says that it is executing
    resume_asyncgen: fn(Agent, Handle, Resume, JsVal) -> Option(Agent),
    // steps of a generator for next or a builtin that goes through it, the first of
    // which sends the value. What it yields goes onto the list with so many values, until
    // there are as many as the next number says, or a cell has got the id at the end.
    // None if that takes the long way
    take_from_generator: fn(
      Agent,
      Handle,
      Resume,
      JsVal,
      List(JsVal),
      Int,
      Int,
      Int,
    ) -> Option(#(GenTaken, Agent)),
    // runs the jobs at the front of the queue, for as long as each is that and no
    // collection is due
    resume_turns: fn(Agent) -> Agent,
  )
}

// field order is abi (arc_rt_layout.hrl); hot fields only, rest in meta
// what a heap write leaves alone, kept out of the record it copies
pub type Store {
  Store(
    // what threaded code goes straight to, see arc_rt_callees_ffi
    callees: Callees,
    shapes: Dict(Int, ShapeDesc),
    next_shape: Int,
    ics: Dict(Int, IcEntry),
    // by proto id, for the chains nothing exotic is on
    plain_write_protos: Dict(Int, WriteMemo),
    // bumped on any write to a global object cell, for global read caches
    global_epoch: Int,
    ops: JsOps,
    microtasks: JobQueue,
    roots: Roots,
    meta: StoreMeta,
  )
}

/// what stays alive although no cell or variable may hold it
pub type Roots {
  Roots(
    // until it is released
    pinned: Set(Handle),
    // those of them made since the last gc, all that a minor one has to know of
    fresh: Set(Handle),
    // what the host's functions hold, and they never go
    host: List(Handle),
    // the import hook as the last gc saw it
    seen: Option(Option(HostFnEntry)),
  )
}

/// a promise, and the async context it was rejected in
pub type Rejection {
  Rejection(promise: Handle, context: JsVal)
}

/// formatters worth keeping, newest first and only a few of each
pub type Formatters {
  Formatters(
    // making one costs as much as some fifty uses of it
    dates: List(#(DateTimePattern, date_time.Formatter)),
    made: List(#(FormatterRequest, IntlData)),
  )
}

/// all that a formatter was made from. Two equal ones give equal formatters
pub type FormatterRequest {
  FormatterRequest(
    use_: FormatterUse,
    locales: List(String),
    options: Option(Cell),
    // the cell that the options inherit from
    inherited: Option(Cell),
    time_zone: time_zone.TimeZone,
  )
}

/// what reads the options, which decides what it makes of those left out
pub type FormatterUse {
  ForService(ConstructibleService)
  ForLocaleDate
  ForLocaleTime
  ForLocaleDateTime
}

/// what was compiled for the closures of a function that waited
pub type LazyCode {
  /// Just one of them, this function object, has run it. Much of what a bundle
  /// runs at load is made and called once, so the code goes with it, or when it
  /// hasn't run in `rests` full gcs. Then it is the stub with the record again
  RanBy(
    function: Handle,
    template: FuncTemplate,
    stub: FuncTemplate,
    record: BitArray,
    rests: Int,
  )
  /// it went
  LetGo
  /// several use it, or it was let go too early, so it stays
  ForAll(template: FuncTemplate)
}

/// how often a function has run as a draft, and what its writes found lately. Made
/// and read by arc_interp_thread_ffi
pub type DraftRun

// written even less often
pub type StoreMeta {
  StoreMeta(
    // how many cells may be made between collections
    gc_threshold: Int,
    // in cells, a long array or a large map or set counting as many
    live_count: Int,
    next_private_id: Int,
    next_symbol_id: Int,
    next_unit_id: Int,
    // may also hold some that were handled since
    unhandled_rejections: List(Rejection),
    // cells as of the last gc, ids below young_start are the old generation
    old_gen: Arena(Cell),
    young_start: Int,
    // live_count right after the last major gc
    major_live: Int,
    // one put off for longer counts for more
    minors_since_major: Int,
    // the protos whose chain takes plain index writes, see arc_rt_obj_ffi
    plain_index_protos: Dict(Int, IndexMemo),
    // embedder value carried across promise jobs, undefined until a host sets it
    async_context_mapping: JsVal,
    // functions compiled on first call, by unit and where in what it keeps
    lazy_code: Dict(#(Int, Int), LazyCode),
    // threaded forms by template id. A full gc moves them to `threaded_before`
    // and the next drops those that nothing asked for in between, unless
    // `ran_before` gives them longer
    threaded: Dict(Int, FuncTemplate),
    threaded_before: Dict(Int, FuncTemplate),
    // those of functions called just once so far, which any gc drops
    ran_once: Dict(Int, FuncTemplate),
    // the ids of what was dropped. Code that has to be built again after that only
    // goes at the last of so many full gcs in a row that nothing asks for it in
    ran_before: Dict(Int, Int),
    // the names threaded code shares, and how often each first draft has run;
    // a full gc drops both
    thread_keys: Dict(Int, PropertyKey),
    draft_runs: Dict(Int, DraftRun),
    // names that data gave to an object, and the shape it had, where no shape
    // comes after that. A full gc drops them
    names_met: Dict(#(Int, ShapeStep), Nil),
    hooks: HostHooks,
    next_template_id: Int,
    // the packed syntax of the functions that each unit left for their first
    // calls
    unit_syntax: Dict(Int, BitArray),
    // how many bytes the syntax and origins of units took after the last look
    // for dead ones
    units_kept: Int,
    // for the units that came from a file or another place with a name
    unit_origins: Dict(Int, UnitOrigin),
    kept: Kept,
    host_fns: Dict(Int, HostFnEntry),
    // those that were alive at the last gc, and those made since
    realms: List(Handle),
    import_hook: Option(HostFnEntry),
    waiters: List(AsyncWaiter),
    // zones loaded through hooks.load_time_zone, by proper id
    tz_zones: Dict(String, time_zone.Zone),
    formatters: Formatters,
    // finding out that a long string is fine takes a look at all of it
    seen_subject: SeenSubject,
    // sums of the lists of keys JSON.parse has met that have no shape, and
    // whether the next object with them gets one
    json_keys: Dict(Int, Bool),
    // live_count and minors_since_major right after the last gc that was a major
    // one of just what a nested run had made, 0 with none since the last major
    run_major_live: Int,
    run_major_minors: Int,
    // and where that run began
    run_major_began: Int,
    // how often a gc that would have freed little was put off since the last one
    times_put_off: Int,
    // threaded code may know a box by any id below this, so no other cell gets one
    boxes_known: Int,
    held_for_job: HeldForJob,
    // next_shape when shapes that nothing has were last put to rest
    shapes_rested: Int,
  )
}

/// Objects that a WeakRef was made for or gave out in this job, by id. They live
/// until it ends, so that no job sees one of them go. `fresh` has those since the
/// last gc
pub type HeldForJob {
  NothingHeld
  HeldForJob(ids: Dict(Handle, Nil), fresh: List(Handle))
}

/// the functions that threaded code goes straight to, see arc_rt_callees_ffi
pub type Callees

/// cells an embedder asked to keep for good: ids below `below`, as `cells`
/// held them then; a full gc leaves them alone. `below` 0 is nothing kept
pub type Kept {
  Kept(
    below: Int,
    cells: Arena(Cell),
    weak_ids: List(Int),
    count: Int,
    // how many roots were pinned then
    pins: Int,
    // the first shape made after that
    shapes: Int,
  )
}

// every heap write copies this, so it holds little; field order is abi
// (arc_rt_layout.hrl)
pub type Agent {
  Agent(
    cells: Arena(Cell),
    next_id: Int,
    // a collection is due once next_id gets here
    gc_at: Int,
    prop_seq: Int,
    // gc only collects when this is 0
    call_depth: Int,
    frames: List(FrameInfo),
    realm: Realm,
    store: Store,
    // here because every match writes them
    regexp_statics: LegacyStatics,
    // what the running realm's global names were last read as, by key id;
    // emptied by whatever could change an answer
    globals: Dict(Int, #(String, JsVal)),
  )
}

pub type AsyncWaiter {
  AsyncWaiter(
    owner: SabOwner,
    ref: WaiterRef,
    promise: Handle,
    deadline: Option(Int),
  )
}

pub type FrameInfo {
  FrameInfo(name: String, unit_id: Int, line: Int)
  // the interpreter's `behind` innermost frames, which nothing has looked at
  // yet. The innermost is at `pc`
  Unlisted(innermost: RunningFrame, pc: Int, behind: Int)
}

/// see arc/rt/error_stack
pub type ErrorStack {
  /// the message is a string, and every frame a FrameInfo
  Stack(name: String, message: JsVal, frames: List(FrameInfo))
  NoStack
}

pub type RunningFrame

pub type HostTerm

pub type HostFnEntry {
  HostFnEntry(
    call: fn(Agent, List(JsVal), JsVal, JsVal) -> #(Result(JsVal, JsVal), Agent),
  )
}
