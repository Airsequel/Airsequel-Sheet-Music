// Reads and changes the tempo of Standard MIDI Files, as written by
// LilyTub. Has no browser-only dependencies, so it can also run in Node.

const tempoType = 0x51
const timeSignatureType = 0x58

/** The meta events of all tracks as `{ tick, type, offset }`, where
 * `offset` is the position of the event's data in the file. */
function metaEvents (bytes) {
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength)
  const events = []
  // The header chunk is followed by the track chunks,
  // each with an 8 byte header (type, length)
  let trackStart = 8 + view.getUint32(4)
  while (trackStart + 8 <= bytes.length) {
    let pos = trackStart + 8
    const trackEnd = Math.min(pos + view.getUint32(trackStart + 4), bytes.length)
    let tick = 0
    let status = 0
    const readVarInt = () => {
      let value = 0
      let byte
      do {
        byte = bytes[pos++]
        value = (value << 7) | (byte & 0x7f)
      } while (byte & 0x80)
      return value
    }

    while (pos < trackEnd) {
      tick += readVarInt()
      // Without a status byte, the event has the one of the previous event
      if (bytes[pos] & 0x80) status = bytes[pos++]

      if (status === 0xff) {
        const type = bytes[pos++]
        const length = readVarInt()
        events.push({ tick, type, offset: pos })
        pos += length
      }
      else if (status >= 0xf0) {
        const length = readVarInt()
        pos += length
      }
      else {
        // Program changes and channel pressure have one data byte
        const kind = status >> 4
        pos += kind === 0xc || kind === 0xd ? 1 : 2
      }
    }
    trackStart = trackEnd
  }
  return events
}

const readUint24 = (bytes, offset) =>
  (bytes[offset] << 16) | (bytes[offset + 1] << 8) | bytes[offset + 2]

/** The tempo at the start of a MIDI file in beats per minute. A beat is
 * the one of the time signature, e.g. a dotted quarter in 6/8. */
export function readBpm (bytes) {
  const events = metaEvents(bytes)
  const first = (wanted) =>
    events.find(({ tick, type }) => tick === 0 && type === wanted)
  const tempo = first(tempoType)
  const timeSignature = first(timeSignatureType)
  const quartersPerMinute =
    tempo ? 6e7 / readUint24(bytes, tempo.offset) : 120
  // In MIDI clocks, of which a quarter has 24
  const beatLength = timeSignature ? bytes[timeSignature.offset + 2] : 24
  return quartersPerMinute * 24 / (beatLength || 24)
}

/** A copy of a MIDI file that is played `factor` times as fast */
export function scaleTempo (bytes, factor) {
  const scaled = bytes.slice()
  for (const { type, offset } of metaEvents(bytes)) {
    if (type !== tempoType) continue
    // Microseconds per quarter
    const value = Math.min(
      0xffffff,
      Math.max(1, Math.round(readUint24(bytes, offset) / factor))
    )
    scaled[offset] = value >> 16
    scaled[offset + 1] = (value >> 8) & 0xff
    scaled[offset + 2] = value & 0xff
  }
  return scaled
}
