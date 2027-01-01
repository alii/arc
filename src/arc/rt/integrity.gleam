/// What may still be done to an object's own properties. The first two are the atoms
/// of a Bool: the Erlang side asks only whether an object is `true`, so extensible.
///
/// An array's elements have no attributes of their own. `Sealed` and `Frozen` are
/// theirs, and its length's, while any other property was given attributes to match.
pub type Integrity {
  True
  /// no property can be added
  False
  /// and none can be deleted
  Sealed
  /// and none can be written
  Frozen
}
