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

/** Tells the time of each moment of a MIDI file. Moments are in whole notes
 * from its start. */
export function readTempoMap (bytes) {
  const ticksPerWhole = 4 * ((bytes[12] << 8) | bytes[13])
  const events = metaEvents(bytes)
    .map((event) => ({ ...event, when: event.tick / ticksPerWhole }))
    .sort((a, b) => a.tick - b.tick)

  // Sections of constant tempo
  const sections = [{ when: 0, seconds: 0, wholeSeconds: 2 }]
  const beatLengths = [{ when: 0, length: 1 / 4 }]
  for (const { type, offset, when } of events) {
    if (type === tempoType) {
      const last = sections.at(-1)
      sections.push({
        when,
        seconds: last.seconds + (when - last.when) * last.wholeSeconds,
        wholeSeconds: 4 * readUint24(bytes, offset) / 1e6,
      })
    }
    else if (type === timeSignatureType) {
      // In MIDI clocks, of which a quarter has 24
      beatLengths.push({ when, length: (bytes[offset + 2] || 24) / 96 })
    }
  }

  const epsilon = 1e-6
  const lastUntil = (entries, when) =>
    entries.findLast((entry) => entry.when <= when + epsilon) ?? entries[0]
  return {
    secondsAt (when) {
      const section = lastUntil(sections, when)
      return section.seconds + (when - section.when) * section.wholeSeconds
    },
    /** The length of a beat in whole notes, e.g. 3/8 in 6/8 */
    beatLengthAt: (when) => lastUntil(beatLengths, when).length,
  }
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
