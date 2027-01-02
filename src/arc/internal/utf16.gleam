pub fn is_high(cu: Int) -> Bool {
  cu >= 0xD800 && cu <= 0xDBFF
}

pub fn is_low(cu: Int) -> Bool {
  cu >= 0xDC00 && cu <= 0xDFFF
}

// §11.1.3, caller already checked is_high and is_low
pub fn combine(high: Int, low: Int) -> Int {
  0x10000 + { high - 0xD800 } * 0x400 + { low - 0xDC00 }
}

/// the two units of a codepoint past U+FFFF
pub fn high(codepoint: Int) -> Int {
  0xD800 + { codepoint - 0x10000 } / 0x400
}

pub fn low(codepoint: Int) -> Int {
  0xDC00 + codepoint % 0x400
}
