// Packs LilyTub's data directory (crates/lilytub/data) into one gzipped
// bundle, which src/lilytub-worker.js loads and `unpackData` in
// src/lilytub.js decodes: a little-endian u32 giving the length of a JSON
// list of [path, size] pairs, the list, then the files' contents one
// after another. The same format as LilyTub's playground/build.mjs.
//
// Usage: node scripts/pack-lilytub-data.mjs DATA_DIR OUT_FILE

import fs from "node:fs"
import path from "node:path"
import zlib from "node:zlib"

const [dataDir, outFile] = process.argv.slice(2)
if (!dataDir || !outFile) {
  console.error("Usage: node pack-lilytub-data.mjs DATA_DIR OUT_FILE")
  process.exit(1)
}

/** Every file under `dir`, as paths relative to it, sorted. */
function walk (dir, prefix = "") {
  return fs
    .readdirSync(dir, { withFileTypes: true })
    .flatMap((entry) => {
      const rel = prefix + entry.name
      if (entry.isDirectory()) {
        return walk(path.join(dir, entry.name), `${rel}/`)
      }
      if (entry.name === "GNUmakefile" || entry.name === ".DS_Store") {
        return []
      }
      return [rel]
    })
    .sort()
}

const files = walk(dataDir)
  .map((rel) => [rel, fs.readFileSync(path.join(dataDir, rel))])
const header = Buffer.from(
  JSON.stringify(files.map(([rel, data]) => [rel, data.length]))
)
const length = Buffer.alloc(4)
length.writeUInt32LE(header.length)
fs.writeFileSync(
  outFile,
  zlib.gzipSync(
    Buffer.concat([length, header, ...files.map(([, data]) => data)]),
    { level: 9 }
  )
)
