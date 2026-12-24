// Engraves LilyPond (.ly) sources to PDF with LilyTub
// (https://github.com/ad-si/LilyTub), the `lilytub` binary built for
// wasm32-wasip1, on an in-memory file system.
// Used by lilytub-worker.js. Has no browser-only dependencies,
// so it can also run in Node.

import {
  WASI,
  File,
  Directory,
  OpenFile,
  ConsoleStdout,
  PreopenDirectory,
  WASIProcExit,
} from "@bjorn3/browser_wasi_shim"
import { timingCode } from "./timing.js"

/** Decodes LilyTub's data bundle (as written by its playground/build.mjs):
 * a little-endian u32 giving the length of a JSON list of [path, size]
 * pairs, the list, then the files' contents one after another. */
export function unpackData (bytes) {
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength)
  const headerLength = view.getUint32(0, true)
  const header = JSON.parse(
    new TextDecoder().decode(bytes.subarray(4, 4 + headerLength))
  )
  const files = new Map()
  let offset = 4 + headerLength
  for (const [path, size] of header) {
    files.set(path, bytes.subarray(offset, offset + size))
    offset += size
  }
  return files
}

/** A read-only directory tree from a map of relative paths to contents.
 * Must be rebuilt for every run, as directories keep a link to their
 * parent. */
function directoryTree (files) {
  const root = new Map()
  for (const [path, data] of files) {
    const parts = path.split("/")
    let dir = root
    for (const part of parts.slice(0, -1)) {
      if (!dir.has(part)) dir.set(part, new Map())
      dir = dir.get(part)
    }
    dir.set(parts.at(-1), data)
  }
  const build = (entries) =>
    new Map(
      [...entries].map(([name, value]) => [
        name,
        value instanceof Map
          ? new Directory(build(value))
          : new File(value, { readonly: true }),
      ])
    )
  return build(root)
}

/** LilyPond code that transposes everything after it by a number of
 * semitones. It hooks into the processing of each score's music, so it
 * works for any file, however its music is written.
 *
 * Every number of semitones has two spellings (e.g. up 1 from C is C♯
 * or D♭), 12 steps apart on the circle of fifths. For each score, the
 * one that leaves the fewest accidentals in its key signatures is used. */
const transposingCode = (semitones) => `
#(let* ((semitones ${semitones})
        (up-fifths (modulo (* 7 semitones) 12)))

  ;; Sharps (positive) or flats (negative) of a key signature
  (define (key-fifths key-change)
    (* 2 (apply + (map cdr (ly:music-property key-change 'pitch-alist '())))))

  (define (accidentals keys fifths)
    (apply + (map (lambda (key) (abs (+ key fifths))) keys)))

  ;; The interval that spans the semitones and moves keys by the fifths
  (define (interval fifths)
    (let* ((octaves (/ (- semitones (* 7 fifths)) 12))
           (steps (+ (* 4 fifths) (* 7 octaves)))
           (octave (floor (/ steps 7)))
           (step (modulo steps 7))
           (natural (+ (* 12 octave) (list-ref '(0 2 4 5 7 9 11) step))))
      (ly:make-pitch octave step (/ (- semitones natural) 2))))

  (define (transpose-score music . _)
    (let* ((found (map key-fifths (extract-named-music music 'KeyChangeEvent)))
           (keys (if (null? found) '(0) found))
           (down-fifths (- up-fifths 12)))
      (ly:music-transpose
       music
       (interval (if (< (accidentals keys up-fifths)
                        (accidentals keys down-fifths))
                     up-fifths
                     down-fifths)))))

  (set! toplevel-music-functions
        (cons transpose-score toplevel-music-functions)))
`

const timingPath = "/work/timing.txt"

/** The file that is engraved: it sets up what is wanted
 * and then includes the actual file */
const wrapper = (semitones) => [
  '\\version "2.24.0"',
  timingCode(timingPath),
  semitones === 0 ? "" : transposingCode(semitones),
  '\\include "source.ly"',
  "",
].join("\n")

/** Engraves `source` (the bytes of a .ly file) to PDF, transposed by
 * `semitones` (0 = as written).
 * `module` is the compiled lilytub.wasm, `dataFiles` the unpacked data
 * bundle. Every run gets a fresh instance, as the Scheme interpreter's
 * heap is never freed during a run.
 * Returns `{ exitCode, pdf, midis, timing, log }`, where `pdf` is the
 * bytes of the first PDF written (a score with several \book blocks writes several),
 * or null if none was written, and `midis` the bytes of the MIDI files
 * (one per \midi block) in the order of their scores. `timing` relates
 * them to the pages (see `readTimelines`). */
export async function engrave (module, dataFiles, source, semitones = 0) {
  const log = []
  const output = () => {
    const decoder = new TextDecoder()
    let pending = ""
    const stream = new ConsoleStdout((bytes) => {
      const lines = (pending + decoder.decode(bytes, { stream: true }))
        .split("\n")
      pending = lines.pop()
      log.push(...lines)
    })
    stream.flush = () => {
      if (pending) log.push(pending)
      pending = ""
    }
    return stream
  }
  const stdout = output()
  const stderr = output()
  const work = new PreopenDirectory(
    "/work",
    new Map([
      ["score.ly", new File(new TextEncoder().encode(wrapper(semitones)))],
      ["source.ly", new File(source)],
    ])
  )
  const data = new PreopenDirectory("/data", directoryTree(dataFiles))
  const args = [
    "lilytub",
    "--pdf",
    "-dno-point-and-click",
    "-o",
    "/work/score",
    "/work/score.ly",
  ]
  const env = ["LILYTUB_DATADIR=/data", "HOME=/work"]
  const fds = [new OpenFile(new File([])), stdout, stderr, data, work]
  // Without `debug: false` the shim logs every call
  const wasi = new WASI(args, env, fds, { debug: false })
  const instance = await WebAssembly.instantiate(module, {
    wasi_snapshot_preview1: wasi.wasiImport,
  })

  let exitCode
  try {
    exitCode = wasi.start(instance)
  }
  catch (error) {
    if (error instanceof WASIProcExit) {
      exitCode = error.code
    }
    else {
      log.push(`fatal error: ${error}`)
      exitCode = 134
    }
  }
  stdout.flush()
  stderr.flush()

  const pdfName = [...work.dir.contents.keys()]
    .filter((name) => name.endsWith(".pdf"))
    .sort()[0]
  const pdf = pdfName ? work.dir.contents.get(pdfName).data : null
  // Named score.midi, score-1.midi, score-2.midi, …
  const midis = [...work.dir.contents.keys()]
    .map((name) => ({ name, match: name.match(/^score(?:-(\d+))?\.midi?$/) }))
    .filter(({ match }) => match)
    .sort((a, b) => Number(a.match[1] ?? 0) - Number(b.match[1] ?? 0))
    .map(({ name }) => work.dir.contents.get(name).data)
  const timingFile = work.dir.contents.get("timing.txt")
  const timing = timingFile ? new TextDecoder().decode(timingFile.data) : ""
  return { exitCode, pdf, midis, timing, log }
}
