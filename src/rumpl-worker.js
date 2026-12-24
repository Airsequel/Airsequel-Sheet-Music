// Web Worker that renders MIDI files to audio with Rumpl, a chunk at a
// time as the page asks for them. rumpl.wasm lives in static/lilytub/
// (see the makefile) and is only loaded once the first score is played.
//
// Messages from the page, each with the `id` of a playback:
//   { type: "start", id, midis, sampleRate, from }
//                                             begins rendering the MIDI
//                                             files, one after another,
//                                             from the position `from`
//   { type: "render", id, frames }            asks for the next chunk
//   { type: "stop", id }                      ends it
// Messages to the page:
//   { type: "chunk", id, left, right, position, done }
//                                             the chunk's two channels
//                                             and its position
//   { type: "error", id, message }
//
// A position is { index, seconds }: the MIDI file and the time in it.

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

// The playback being rendered: { id, midis, sampleRate, position, player }
// where `position` is the one of the next chunk
let current = null

function end () {
  current?.player?.free()
  current = null
}

onmessage = async ({ data }) => {
  if (data.type === "start") {
    end()
    const { id, midis, sampleRate, from } = data
    current = { id, midis, sampleRate, position: from, player: null }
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
    const { midis, sampleRate, position } = current
    const { index, seconds } = position
    current.player ??= rumpl.player(midis[index], sampleRate, seconds)
    const { left, right } = current.player.render(data.frames)
    let done = false
    if (left.length < data.frames) {
      current.player.free()
      current.player = null
      current.position = { index: index + 1, seconds: 0 }
      done = index + 1 >= midis.length
      if (done) current = null
    }
    else {
      current.position =
        { index, seconds: seconds + left.length / sampleRate }
    }
    postMessage(
      { type: "chunk", id: data.id, left, right, position, done },
      [left.buffer, right.buffer]
    )
  }
  catch (error) {
    end()
    postMessage({ type: "error", id: data.id, message: String(error) })
  }
}
