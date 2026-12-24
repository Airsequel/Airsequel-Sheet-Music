// Plays MIDI files with Rumpl, which renders them in a worker
// (rumpl-worker.js). Half a second of sound is requested at a time and two
// seconds are kept queued, each chunk an AudioBuffer that starts where the
// one before ends. So playback starts after the first chunk, and the whole
// piece is never held in memory at once.
// Adapted from the playground of LilyTub.

import RumplWorker from "./rumpl-worker.js?worker"

const chunkSeconds = 0.5
const aheadSeconds = 2
const startDelaySeconds = 0.05

// Shared by all playbacks, so that Rumpl is only loaded once
let context = null
let worker = null
let lastId = 0
let current = null

function getWorker () {
  if (!worker) {
    worker = new RumplWorker()
    worker.onmessage = ({ data }) => {
      if (current?.id === data.id) current.receive(data)
    }
    worker.onerror = (event) => {
      worker = null // So that the next playback tries again
      current?.fail(event.message || "The audio worker failed to start")
    }
  }
  return worker
}

class Playback {
  constructor (midis, from, onEnded) {
    this.id = ++lastId
    this.from = from
    this.onEnded = onEnded
    this.worker = getWorker()
    this.output = context.createGain()
    this.output.connect(context.destination)
    this.sources = new Set()
    this.chunks = [] // { start, position } of the scheduled chunks
    this.chunkFrames = Math.round(context.sampleRate * chunkSeconds)
    this.requested = 0 // Number of chunks
    this.endTime = 0 // Context time at which the next chunk starts
    this.done = false
    this.worker.postMessage(
      { type: "start", id: this.id, midis, sampleRate: context.sampleRate, from }
    )
    this.request()
  }

  /** Asks for chunks until enough are queued or requested */
  request () {
    if (this.done) return
    let ahead = Math.max(0, this.endTime - context.currentTime)
      + this.requested * chunkSeconds
    while (ahead < aheadSeconds) {
      this.worker.postMessage(
        { type: "render", id: this.id, frames: this.chunkFrames }
      )
      this.requested++
      ahead += chunkSeconds
    }
  }

  receive (message) {
    if (message.type === "error") {
      this.fail(message.message)
      return
    }
    this.requested--
    this.done ||= message.done
    if (message.left.length > 0) this.schedule(message)
    this.request()
    this.finishIfDone()
  }

  schedule ({ left, right, position }) {
    const { sampleRate, currentTime } = context
    const buffer = context.createBuffer(2, left.length, sampleRate)
    buffer.copyToChannel(left, 0)
    buffer.copyToChannel(right, 1)
    const source = context.createBufferSource()
    source.buffer = buffer
    source.connect(this.output)
    // At the start, or after the worker fell behind, which leaves a gap,
    // the chunk starts as soon as possible, on a whole frame
    const start = this.endTime > currentTime
      ? this.endTime
      : Math.ceil((currentTime + startDelaySeconds) * sampleRate) / sampleRate
    source.start(start)
    this.endTime = start + left.length / sampleRate
    this.chunks.push({ start, position })
    this.sources.add(source)
    source.onended = () => {
      this.sources.delete(source)
      if (current !== this) return
      this.request()
      this.finishIfDone()
    }
  }

  /** The position (see rumpl-worker.js) of the sound heard now */
  get position () {
    const now = context.currentTime - (context.outputLatency || 0)
    const chunk = this.chunks.findLast(({ start }) => start <= now)
    if (!chunk) return this.from
    const { index, seconds } = chunk.position
    // After a gap, the sound stays at the end of the last chunk
    return {
      index,
      seconds: seconds + Math.min(now - chunk.start, chunkSeconds),
    }
  }

  finishIfDone () {
    if (this.done && this.requested <= 0 && this.sources.size === 0) {
      this.stop()
      this.onEnded()
    }
  }

  fail (message) {
    console.error("score-player:", message)
    this.stop()
    this.onEnded()
  }

  stop () {
    if (current !== this) return
    current = null
    this.worker.postMessage({ type: "stop", id: this.id })
    // Fade out, as an abrupt end would click
    this.output.gain.setTargetAtTime(0, context.currentTime, 0.02)
    setTimeout(() => {
      for (const source of this.sources) source.stop()
      this.output.disconnect()
      if (!current) context.suspend()
    }, 150)
  }
}

/** Plays MIDI files (Uint8Arrays) one after another, instead of whatever
 * is played, from the position `from` (see rumpl-worker.js).
 * Returns the playback, which can be stopped with `stop()`.
 * `onEnded` is called at the end or if playing failed, but not after
 * `stop()`. */
export function playMidis (midis, from, onEnded) {
  current?.stop()
  context ??= new AudioContext()
  // Permitted by autoplay policies, as playing is the result of a click
  context.resume()
  current = new Playback(midis, from, onEnded)
  return current
}
