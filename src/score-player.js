// Plays MIDI files with Rumpl, which renders them in a worker
// (rumpl-worker.js). Half a second of sound is requested at a time and two
// seconds are kept queued, each chunk an AudioBuffer that starts where the
// one before ends. So playback starts after the first chunk, and the whole
// piece is never held in memory at once.
// Adapted from the playground of LilyTub.

import { acquireContext, releaseContext } from "./audio-context.js"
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
  constructor ({ midis, timelines, factor, from, align, onEnded }) {
    this.id = ++lastId
    this.timelines = timelines
    this.factor = factor
    /** Whether it goes on with the previous playback at another tempo */
    this.continued = from !== undefined
    this.from = from ?? { index: 0, seconds: 0 }
    this.align = align
    /** Context time of the first sound, once it is known */
    this.startTime = null
    this.onEnded = onEnded
    this.worker = getWorker()
    this.output = context.createGain()
    this.output.connect(context.destination)
    this.sources = new Set()
    this.chunks = [] // { start, end, position } of the scheduled chunks
    this.chunkFrames = Math.round(context.sampleRate * chunkSeconds)
    this.requested = 0 // Number of chunks
    this.endTime = 0 // Context time at which the next chunk starts
    this.done = false
    this.worker.postMessage(
      {
        type: "start",
        id: this.id,
        midis,
        sampleRate: context.sampleRate,
        from: this.from,
      }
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
    let start = this.endTime
    if (start <= currentTime) {
      start = currentTime + startDelaySeconds
      if (this.startTime === null && !this.continued) {
        const [firstBeat = 0] = this.beatsFrom(position)
        start = this.align(start, firstBeat - position.seconds)
      }
      start = Math.ceil(start * sampleRate) / sampleRate
    }
    this.startTime ??= start
    source.start(start)
    this.endTime = start + left.length / sampleRate
    this.chunks.push({ start, end: this.endTime, position })
    this.sources.add(source)
    source.onended = () => {
      this.sources.delete(source)
      if (current !== this) return
      this.request()
      this.finishIfDone()
    }
  }

  /** The times of the beats from a position (see rumpl-worker.js) on,
   * in seconds in its MIDI file. They go on after the end of the music. */
  * beatsFrom ({ index, seconds }) {
    const beats = this.timelines[index]?.beats ?? []
    for (const beat of beats) {
      if (beat / this.factor >= seconds) yield beat / this.factor
    }
    if (beats.length < 2) return
    const last = beats.at(-1)
    const length = last - beats.at(-2)
    for (let beat = last + length; ; beat += length) {
      if (beat / this.factor >= seconds) yield beat / this.factor
    }
  }

  /** The context times of the beats from `from` until before `to`,
   * as far as they are scheduled yet */
  beatsBetween (from, to) {
    const times = []
    for (const { start, end, position } of this.chunks) {
      if (end <= from || start >= to) continue
      for (const beat of this.beatsFrom(position)) {
        const time = start + (beat - position.seconds)
        if (time >= Math.min(end, to)) break
        if (time >= from) times.push(time)
      }
    }
    return times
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
      releaseContext()
    }, 150)
  }
}

/** What is played, or null */
export const currentPlayback = () => current

/** Plays MIDI files one after another, instead of whatever is played.
 * Returns the playback, which can be stopped with `stop()`.
 *
 * `midis`: the files as Uint8Arrays
 * `timelines`: see `readTimelines` in timing.js
 * `factor`: how much faster the files are than the timelines
 * `from`: the position (see rumpl-worker.js) to go on from, if any
 * `align`: called with the earliest time to start and the seconds from
 *   there to the first beat, returns the time to start
 * `onEnded`: called at the end or if playing failed, but not after `stop()` */
export function playMidis (options) {
  current?.stop()
  context = acquireContext()
  current = new Playback(options)
  return current
}
