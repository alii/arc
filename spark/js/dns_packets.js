"use strict";

// the questions put to name servers and what they answer, laid out as rfc 1035
// has it

const { Buffer } = require("node:buffer");

const types = {
  A: 1,
  NS: 2,
  CNAME: 5,
  SOA: 6,
  PTR: 12,
  MX: 15,
  TXT: 16,
  AAAA: 28,
  SRV: 33,
  NAPTR: 35,
  TLSA: 52,
  ANY: 255,
  CAA: 257,
};
const typeNames = new Map(Object.entries(types).map(([name, number]) => [number, name]));

// undefined if no host can be called that
function encodeName(name) {
  const labels = name.replace(/\.$/, "").split(".");
  if (labels.length === 1 && labels[0] === "") return Buffer.from([0]);
  const parts = [];
  for (const label of labels) {
    const bytes = Buffer.from(label, "latin1");
    if (bytes.length === 0 || bytes.length > 63) return undefined;
    parts.push(Buffer.from([bytes.length]), bytes);
  }
  const whole = Buffer.concat([...parts, Buffer.from([0])]);
  return whole.length > 255 ? undefined : whole;
}

// one question, with the flag that asks the server to find out for us
function question(id, name, type) {
  const encoded = encodeName(name);
  if (encoded === undefined) return undefined;
  const head = Buffer.from([id >> 8, id & 255, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0]);
  const tail = Buffer.from([types[type] >> 8, types[type] & 255, 0, 1]);
  return Buffer.concat([head, encoded, tail]);
}

class BadPacket extends Error {}

class Reader {
  constructor(bytes, at = 0, end = bytes.length) {
    this.bytes = bytes;
    this.at = at;
    this.end = end;
  }
  take(count) {
    if (this.at + count > this.end) throw new BadPacket();
    this.at += count;
    return this.at - count;
  }
  u8() {
    return this.bytes[this.take(1)];
  }
  u16() {
    return this.bytes.readUInt16BE(this.take(2));
  }
  u32() {
    return this.bytes.readUInt32BE(this.take(4));
  }
  slice(count) {
    const from = this.take(count);
    return this.bytes.subarray(from, from + count);
  }
  // text with its length in front
  text() {
    return this.slice(this.u8()).latin1Slice();
  }
  rest() {
    return this.slice(this.end - this.at);
  }
  // a name can end by pointing at the end of an earlier one
  name() {
    const labels = [];
    let reader = this;
    for (let hops = 0; ; ) {
      const size = reader.u8();
      if (size === 0) return labels.join(".");
      if (size < 64) {
        labels.push(
          reader.slice(size).latin1Slice().replace(/[\\.]/g, "\\$&"),
        );
      } else if (size >= 192) {
        const at = ((size & 63) << 8) | reader.u8();
        if (++hops > 128) throw new BadPacket();
        reader = new Reader(this.bytes, at, this.bytes.length);
      } else {
        throw new BadPacket();
      }
    }
  }
}

const ipv6 = (bytes) => {
  const words = [];
  for (let i = 0; i < 16; i += 2) words.push(bytes.readUInt16BE(i).toString(16));
  // the longest run of zeros is left out
  let best = { from: -1, count: 1 };
  for (let from = 0; from < 8; from++) {
    let count = 0;
    while (words[from + count] === "0") count++;
    if (count > best.count) best = { from, count };
  }
  if (best.from === -1) return words.join(":");
  const before = words.slice(0, best.from).join(":");
  const after = words.slice(best.from + best.count).join(":");
  return `${before}::${after}`;
};

// what node shows of each kind of record
const readers = {
  A: (reader) => ({ address: reader.slice(4).join(".") }),
  AAAA: (reader) => ({ address: ipv6(reader.slice(16)) }),
  CNAME: (reader) => ({ value: reader.name() }),
  NS: (reader) => ({ value: reader.name() }),
  PTR: (reader) => ({ value: reader.name() }),
  MX: (reader) => {
    const priority = reader.u16();
    return { exchange: reader.name(), priority };
  },
  TXT: (reader) => {
    const entries = [];
    while (reader.at < reader.end) {
      entries.push(reader.slice(reader.u8()).utf8Slice());
    }
    return { entries };
  },
  SRV: (reader) => {
    const [priority, weight, port] = [reader.u16(), reader.u16(), reader.u16()];
    return { name: reader.name(), port, priority, weight };
  },
  NAPTR: (reader) => {
    const [order, preference] = [reader.u16(), reader.u16()];
    const [flags, service, regexp] = [reader.text(), reader.text(), reader.text()];
    return { flags, service, regexp, replacement: reader.name(), order, preference };
  },
  SOA: (reader) => ({
    nsname: reader.name(),
    hostmaster: reader.name(),
    serial: reader.u32(),
    refresh: reader.u32(),
    retry: reader.u32(),
    expire: reader.u32(),
    minttl: reader.u32(),
  }),
  CAA: (reader) => {
    const critical = reader.u8();
    const tag = reader.text();
    return { critical, [tag]: reader.rest().latin1Slice() };
  },
  TLSA: (reader) => {
    const [certUsage, selector, match] = [reader.u8(), reader.u8(), reader.u8()];
    const bytes = reader.rest();
    const data = bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.length);
    return { certUsage, selector, match, data };
  },
};

// undefined if it isn't laid out right. `code` is 0 when the server found
// something, and `cutShort` means that the rest needs a connection
function answer(bytes) {
  const reader = new Reader(bytes);
  try {
    const id = reader.u16();
    const flags = reader.u16();
    const [questions, answers, authorities, others] = [
      reader.u16(), reader.u16(), reader.u16(), reader.u16(),
    ];
    for (let i = 0; i < questions; i++) {
      reader.name();
      reader.take(4);
    }
    const records = [];
    const cutShort = (flags & 0x200) !== 0;
    for (let i = 0; !cutShort && i < answers + authorities + others; i++) {
      reader.name();
      const type = typeNames.get(reader.u16());
      reader.take(2);
      const ttl = reader.u32();
      const size = reader.u16();
      const from = reader.take(size);
      const read = readers[type];
      if (i >= answers || read === undefined) continue;
      records.push({ type, ttl, data: read(new Reader(bytes, from, from + size)) });
    }
    return { id, isAnswer: (flags & 0x8000) !== 0, cutShort, code: flags & 15, records };
  } catch (error) {
    if (error instanceof BadPacket) return undefined;
    throw error;
  }
}

module.exports = { question, answer };
