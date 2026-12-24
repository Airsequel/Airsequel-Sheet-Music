// Web Worker that engraves LilyPond sources to PDF with LilyTub,
// so that a long run (or an endless loop in a score's Scheme code)
// never blocks the page. lilytub.wasm and its data bundle live in
// static/lilytub/ (see the makefile) and are only loaded once the first
// .ly file is to be shown.
//
// Message from the page: { id, source, semitones }
//   (source: Uint8Array of the .ly file, semitones: transposition)
// Message to the page:   { id, exitCode, pdf, midis, timing, log }
//                        or { id, error }

import { engrave, unpackData } from "./lilytub.js"

const base = "/lilytub/"

async function fetchChecked (url) {
  const response = await fetch(url)
  if (!response.ok) {
    throw new Error(`Cannot load ${url}: HTTP ${response.status}`)
  }
  return response
}

async function loadModule () {
  try {
    return await WebAssembly.compileStreaming(
      fetchChecked(base + "lilytub.wasm")
    )
  }
  catch {
    // Servers that send no `application/wasm` content type
    const response = await fetchChecked(base + "lilytub.wasm")
    return WebAssembly.compile(await response.arrayBuffer())
  }
}

async function loadData () {
  const response = await fetchChecked(base + "data.bin.gz")
  const bytes = new Uint8Array(await response.arrayBuffer())
  // A server may already have removed the gzip layer
  if (bytes[0] !== 0x1f || bytes[1] !== 0x8b) return unpackData(bytes)
  const stream = new Blob([bytes])
    .stream()
    .pipeThrough(new DecompressionStream("gzip"))
  return unpackData(new Uint8Array(await new Response(stream).arrayBuffer()))
}

const ready = Promise.all([loadModule(), loadData()])

onmessage = async ({ data: { id, source, semitones } }) => {
  try {
    const [module, dataFiles] = await ready
    const { exitCode, pdf, midis, timing, log } =
      await engrave(module, dataFiles, source, semitones)
    // Copied, so that they have buffers of their own to transfer
    const pdfCopy = pdf ? pdf.slice() : null
    const midiCopies = midis.map((midi) => midi.slice())
    postMessage(
      { id, exitCode, pdf: pdfCopy, midis: midiCopies, timing, log },
      [pdfCopy, ...midiCopies].filter(Boolean).map(({ buffer }) => buffer)
    )
  }
  catch (error) {
    postMessage({ id, error: String(error) })
  }
}
