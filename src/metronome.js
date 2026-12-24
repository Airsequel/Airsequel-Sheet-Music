// The metronome. While a score is played, it clicks on the beats of the
// score, otherwise at a steady pace. Clicks are scheduled ahead of time via
// the Web Audio API, because JS timers alone are too imprecise.

import { acquireContext, releaseContext } from "./audio-context.js"
import { currentPlayback } from "./score-player.js"

const lookahead = 0.1 // seconds
/** Clicks closer to each other than this are the same beat */
const tolerance = 0.03

let running = null

export class Metronome {
  constructor (bpm) {
    this.bpm = bpm
    this.context = acquireContext()
    this.clicks = [] // { time, oscillator } of the latest clicks
    this.nextTime = this.context.currentTime + lookahead
    this.playback = currentPlayback()
    this.timer = setInterval(() => this.schedule(), 25)
    running = this
  }

  stop () {
    clearInterval(this.timer)
    this.cancelClicks()
    if (running === this) running = null
    releaseContext()
  }

  get beatSeconds () {
    return 60 / this.bpm
  }

  setBpm (bpm) {
    // The next click keeps its distance to the last one in beats
    const now = this.context.currentTime
    const beats = Math.max(0, this.nextTime - now) / this.beatSeconds
    this.bpm = bpm
    this.nextTime = now + beats * this.beatSeconds
  }

  schedule () {
    const now = this.context.currentTime
    const playback = currentPlayback()
    if (playback !== this.playback) {
      this.playback = playback
      // The beats of a score that goes on at another tempo have moved
      if (playback?.continued) this.cancelClicks()
    }

    // At a steady pace until the score starts, if there is one
    let steadyUntil = now + lookahead
    if (playback?.startTime != null) {
      steadyUntil = Math.min(steadyUntil, playback.startTime - tolerance)
    }
    else if (playback?.continued) {
      steadyUntil = now
    }
    while (this.nextTime < now) this.nextTime += this.beatSeconds
    while (this.nextTime < steadyUntil) this.click(this.nextTime)

    if (playback) {
      const last = this.clicks.at(-1)?.time ?? -Infinity
      const from = Math.max(now, last + tolerance)
      for (const time of playback.beatsBetween(from, now + lookahead)) {
        this.click(time)
      }
    }
  }

  click (time) {
    const oscillator = this.context.createOscillator()
    const gain = this.context.createGain()
    oscillator.frequency.value = 1000
    gain.gain.setValueAtTime(1, time)
    gain.gain.exponentialRampToValueAtTime(0.001, time + 0.05)
    oscillator.connect(gain)
    gain.connect(this.context.destination)
    oscillator.start(time)
    oscillator.stop(time + 0.05)
    this.clicks = [...this.clicks.slice(-7), { time, oscillator }]
    this.nextTime = time + this.beatSeconds
  }

  /** Cancels the clicks that are scheduled, but not heard yet */
  cancelClicks () {
    const now = this.context.currentTime
    for (const { time, oscillator } of this.clicks) {
      if (time > now) oscillator.stop()
    }
    this.clicks = this.clicks.filter(({ time }) => time <= now)
  }
}

/** The earliest time from `earliest` on at which a score must start, so
 * that its first beat, `beatOffset` seconds later, falls on a beat of the
 * running metronome (or `earliest` if none is running) */
export function alignToMetronome (earliest, beatOffset) {
  if (!running) return earliest
  const { nextTime, beatSeconds } = running
  const beats = Math.ceil(
    (earliest + beatOffset - nextTime) / beatSeconds - 1e-6
  )
  return nextTime + beats * beatSeconds - beatOffset
}
