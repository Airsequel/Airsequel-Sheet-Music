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

/** Engraves `source` (the bytes of a .ly file) to PDF.
 * `module` is the compiled lilytub.wasm, `dataFiles` the unpacked data
 * bundle. Every run gets a fresh instance, as the Scheme interpreter's
 * heap is never freed during a run.
 * Returns `{ exitCode, pdf, log }`, where `pdf` is the bytes of the first
 * PDF written (a score with several \book blocks writes several),
 * or null if none was written. */
export async function engrave (module, dataFiles, source) {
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
    new Map([["score.ly", new File(source)]])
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
  return { exitCode, pdf, log }
}
