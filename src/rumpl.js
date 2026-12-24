// Renders MIDI files to audio with Rumpl
// (https://github.com/ad-si/Rumpl), a sample-free General MIDI
// synthesizer, as built for LilyTub's playground
// (its crates/playground-audio, for wasm32-unknown-unknown).
// Used by rumpl-worker.js. Has no browser-only dependencies,
// so it can also run in Node.

export class Rumpl {
  /** `module` is the compiled WebAssembly module. */
  constructor (module) {
    this.exports = new WebAssembly.Instance(module, {}).exports
  }

  /** Starts rendering the MIDI file in `midi` (a Uint8Array) at
   * `sampleRate` frames per second, from `start` seconds into it, leaving
   * out the notes before. Throws if it is not a MIDI file. */
  player (midi, sampleRate, start = 0) {
    const e = this.exports
    const pointer = e.alloc(midi.length)
    new Uint8Array(e.memory.buffer, pointer, midi.length).set(midi)
    const player = e.player_new(pointer, midi.length, sampleRate, start)
    e.dealloc(pointer, midi.length)
    if (!player) {
      throw new Error(
        new TextDecoder().decode(
          new Uint8Array(e.memory.buffer, e.error_ptr(), e.error_len())
        )
      )
    }
    return new RumplPlayer(e, player)
  }
}

class RumplPlayer {
  constructor (exports, pointer) {
    this.exports = exports
    this.pointer = pointer
  }

  /** Renders the next `frames` frames and returns them as two
   * Float32Arrays, `left` and `right`: shorter at the end, empty once the
   * file and three seconds after it have been rendered. */
  render (frames) {
    const e = this.exports
    const count = e.player_render(this.pointer, frames)
    // The memory can grow and thereby move, so the results are copied
    const channel = (pointer) =>
      new Float32Array(e.memory.buffer, pointer, count).slice()
    return {
      left: channel(e.player_left(this.pointer)),
      right: channel(e.player_right(this.pointer)),
    }
  }

  free () {
    if (this.pointer) this.exports.player_free(this.pointer)
    this.pointer = 0
  }
}
