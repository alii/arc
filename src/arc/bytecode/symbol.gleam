import gleam/option.{type Option, Some}

pub type WellKnown {
  SymToStringTag
  SymIterator
  SymHasInstance
  SymIsConcatSpreadable
  SymToPrimitive
  SymSpecies
  SymAsyncIterator
  SymMatch
  SymMatchAll
  SymReplace
  SymSearch
  SymSplit
  SymUnscopables
  SymDispose
  SymAsyncDispose
}

pub type SymbolId {
  WellKnownSymbol(which: WellKnown)
  UserSymbol(uid: Int, description: Option(String))
  RegisteredSymbol(key: String)
}

fn well_known_description(which: WellKnown) -> String {
  case which {
    SymToStringTag -> "Symbol.toStringTag"
    SymIterator -> "Symbol.iterator"
    SymHasInstance -> "Symbol.hasInstance"
    SymIsConcatSpreadable -> "Symbol.isConcatSpreadable"
    SymToPrimitive -> "Symbol.toPrimitive"
    SymSpecies -> "Symbol.species"
    SymAsyncIterator -> "Symbol.asyncIterator"
    SymMatch -> "Symbol.match"
    SymMatchAll -> "Symbol.matchAll"
    SymReplace -> "Symbol.replace"
    SymSearch -> "Symbol.search"
    SymSplit -> "Symbol.split"
    SymUnscopables -> "Symbol.unscopables"
    SymDispose -> "Symbol.dispose"
    SymAsyncDispose -> "Symbol.asyncDispose"
  }
}

pub fn description(id: SymbolId) -> Option(String) {
  case id {
    WellKnownSymbol(which) -> Some(well_known_description(which))
    UserSymbol(description:, ..) -> description
    RegisteredSymbol(key:) -> Some(key)
  }
}

pub fn is_registered(id: SymbolId) -> Bool {
  case id {
    RegisteredSymbol(..) -> True
    WellKnownSymbol(_) | UserSymbol(..) -> False
  }
}

pub fn descriptive_string(id: SymbolId) -> String {
  "Symbol(" <> option.unwrap(description(id), "") <> ")"
}
