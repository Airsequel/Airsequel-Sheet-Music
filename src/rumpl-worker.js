// Web Worker that renders MIDI files to audio with Rumpl, a chunk at a
// time as the page asks for them. rumpl.wasm lives in static/lilytub/
// (see the makefile) and is only loaded once the first score is played.
//
// Messages from the page, each with the `id` of a playback:
//   { type: "start", id, midis, sampleRate }  begins rendering the MIDI
//                                             files, one after another
//   { type: "render", id, frames }            asks for the next chunk
//   { type: "stop", id }                      ends it
// Messages to the page:
//   { type: "chunk", id, left, right, done }  the chunk's two channels
//   { type: "error", id, message }

import { Rumpl } from "./rumpl.js"

async function loadRumpl () {
  const response = await fetch("/lilytub/rumpl.wasm")
  if (!response.ok) {
    throw new Error("Cannot load rumpl.wasm: HTTP " + response.status)
  }
  return new Rumpl(await WebAssembly.compile(await response.arrayBuffer()))
}

let rumplPromise = null

function getRumpl () {
  rumplPromise ??= loadRumpl().catch((error) => {
    rumplPromise = null // So that the next playback tries again
    throw error
  })
  return rumplPromise
}

// The playback being rendered: { id, midis, sampleRate, player }
let current = null

function end () {
  current?.player?.free()
  current = null
}

onmessage = async ({ data }) => {
  if (data.type === "start") {
    end()
    const { id, midis, sampleRate } = data
    current = { id, midis: [...midis], sampleRate, player: null }
    return
  }
  if (current?.id !== data.id) return
  if (data.type === "stop") {
    end()
    return
  }

  try {
    const rumpl = await getRumpl()
    // Stopped while Rumpl was loading
    if (current?.id !== data.id) return
    current.player ??= rumpl.player(current.midis.shift(), current.sampleRate)
    const { left, right } = current.player.render(data.frames)
    let done = false
    if (left.length < data.frames) {
      current.player.free()
      current.player = null
      done = current.midis.length === 0
      if (done) current = null
    }
    postMessage(
      { type: "chunk", id: data.id, left, right, done },
      [left.buffer, right.buffer]
    )
  }
  catch (error) {
    end()
    postMessage({ type: "error", id: data.id, message: String(error) })
  }
}
