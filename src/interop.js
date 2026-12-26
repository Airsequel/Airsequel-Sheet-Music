import * as pdfjsLib from "pdfjs-dist"
import PdfWorker from "pdfjs-dist/build/pdf.worker.min.mjs?worker"
import LilyTubWorker from "./lilytub-worker.js?worker"
import { alignToMetronome, Metronome } from "./metronome.js"
import { readBpm, scaleTempo } from "./midi.js"
import { PlaybackCursor } from "./playback-cursor.js"
import { playMidis } from "./score-player.js"
import { placeAt, readTimelines } from "./timing.js"

// Let Vite bundle the worker and hand pdf.js a ready Worker instance.
// This works in both dev and production, unlike pointing workerSrc at a
// bare ESM URL (which fails to instantiate in dev). Only one PDF is open
// at a time here, so a single shared worker port is sufficient.
pdfjsLib.GlobalWorkerOptions.workerPort = new PdfWorker()

const darkQuery = window.matchMedia("(prefers-color-scheme: dark)")

// The LilyTub worker is only started (and its ~14 MB of WebAssembly and
// data only downloaded) once the first LilyPond file is to be shown.
let lilyTubWorker = null
let lilyTubRunId = 0
const lilyTubRuns = new Map()

/** Engraves the bytes of a LilyPond file, transposed by `semitones`.
 * Returns the bytes of the PDF and of the MIDI files (one per score with
 * a \midi block), and how they relate, as `{ pdf, midis, timing }`.
 * Errors and warnings of the run are logged to the console. */
function engraveLilyPond (source, semitones) {
  if (!lilyTubWorker) {
    lilyTubWorker = new LilyTubWorker()
    lilyTubWorker.onmessage = ({ data }) => {
      const run = lilyTubRuns.get(data.id)
      lilyTubRuns.delete(data.id)
      if (run) run(data)
    }
  }
  const id = ++lilyTubRunId
  return new Promise((resolve, reject) => {
    lilyTubRuns.set(id, ({ error, exitCode, pdf, midis, timing, log }) => {
      if (error) {
        reject(new Error(error))
        return
      }
      if (exitCode !== 0) console.warn("LilyTub:\n" + log.join("\n"))
      // LilyPond still writes a PDF for many erroneous scores
      if (pdf) resolve({ pdf, midis, timing })
      else reject(new Error("LilyTub wrote no PDF (exit code " + exitCode + ")"))
    })
    lilyTubWorker.postMessage({ id, source, semitones }, [source.buffer])
  })
}

async function loadLilyPond (url, semitones) {
  const response = await fetch(url)
  if (!response.ok) {
    throw new Error("Cannot load " + url + ": HTTP " + response.status)
  }
  const source = new Uint8Array(await response.arrayBuffer())
  const { pdf, midis, timing } = await engraveLilyPond(source, semitones)
  return {
    pdf: await pdfjsLib.getDocument({ data: pdf }).promise,
    midis,
    timelines: readTimelines(timing, midis),
  }
}

async function loadPdf (url) {
  return { pdf: await pdfjsLib.getDocument({ url }).promise, midis: [] }
}

// Documents are loaded once and shared between the page-count lookup, the
// per-page <pdf-page> elements and the <midi-player>, so each is only
// fetched and parsed a single time. With the `source` "ly", the URL points
// to a LilyPond file, which is engraved first, transposed by `transpose`
// semitones.
const docCache = new Map()

/** The document that an element's attributes refer to.
 * `id` is null if they refer to none. */
function docOf (element) {
  const url = element.getAttribute("url")
  const source = element.getAttribute("source")
  const semitones =
    Number.parseInt(element.getAttribute("transpose"), 10) || 0
  const id = url ? [source, semitones, url].join(" ") : null
  return {
    id,
    url,
    load () {
      if (!docCache.has(id)) {
        docCache.set(
          id,
          source === "ly" ? loadLilyPond(url, semitones) : loadPdf(url)
        )
      }
      return docCache.get(id)
    },
  }
}

// Loads a document only to report its page count, and the tempo of its
// (first) MIDI file or null if it has none, back to Elm via a "numpages"
// event, so Elm can then mount one <pdf-page> per page. Renders nothing.
if (!customElements.get("pdf-doc")) {
  customElements.define("pdf-doc", class extends HTMLElement {
    static get observedAttributes () {
      return ["url", "source", "transpose"]
    }

    connectedCallback () {
      this.load()
    }

    attributeChangedCallback () {
      this.load()
    }

    async load () {
      // Elm sets the attributes one after another, and setting each one
      // calls this. Wait until all are set, as otherwise a new element
      // would start loading with its `url` before its `source` is known.
      await Promise.resolve()
      const doc = docOf(this)
      if (!doc.id || this._loadedId === doc.id) return
      this._loadedId = doc.id
      let numPages = 0
      let midiBpm = null
      try {
        const { pdf, midis } = await doc.load()
        numPages = pdf.numPages
        if (midis.length > 0) midiBpm = Math.round(readBpm(midis[0]))
      }
      catch (error) {
        // A failed load must not be cached, so it can be retried
        docCache.delete(doc.id)
        console.error("pdf-doc: failed to load", doc.url, error)
      }
      // Elm would take a late result for the one of the document that
      // the element shows by now
      if (this._loadedId !== doc.id) return
      if (numPages === 0) this._loadedId = null
      this.dispatchEvent(
        new CustomEvent("numpages", { detail: { numPages, midiBpm } })
      )
    }
  })
}

// Render a PDF page to a <canvas> so it can be displayed exactly like an
// image page (same page numbers, dividers, color schemes and width
// controls applied by the surrounding Elm layout). One element renders
// one page; Elm mounts as many as the document has pages.
if (!customElements.get("pdf-page")) {
  customElements.define("pdf-page", class extends HTMLElement {
    static get observedAttributes () {
      return [
        "url", "source", "transpose", "page", "count", "direction",
        "max-width", "multipage", "center"
      ]
    }

    connectedCallback () {
      this.render()
    }

    attributeChangedCallback (name) {
      // Re-styling is cheap, but re-rendering the page is not, so only
      // the layout-affecting attributes restyle without a full re-render.
      if (name === "direction" || name === "max-width"
          || name === "multipage" || name === "center") {
        this.styleCanvas()
      }
      else {
        this.render()
      }
    }

    styleCanvas () {
      if (!this.canvas) return
      const direction = this.getAttribute("direction") || "vertical"
      const maxWidth = this.getAttribute("max-width")
      const multipage = this.getAttribute("multipage") === "true"
      const style = this.canvas.style
      style.display = "block"
      // object-fit: contain guarantees the page's aspect ratio is never
      // changed, even if the flex layout stretches the canvas box.
      style.objectFit = "contain"
      if (direction === "horizontal") {
        style.alignSelf = "auto"
        if (multipage) {
          // Mirror the horizontal multi-page <img>: cap the width, fill
          // the height.
          style.maxWidth = maxWidth ? maxWidth + "rem" : "none"
          style.maxHeight = "none"
          style.height = "100%"
          style.width = "auto"
        }
        else {
          // Mirror the single-page <img>: fit within the viewport.
          style.maxWidth = "100%"
          style.maxHeight = "100%"
          style.height = "auto"
          style.width = "auto"
        }
      }
      else {
        // Mirror the vertical <img>: full width, capped at max-width.
        style.alignSelf =
          this.getAttribute("center") === "false" ? "flex-start" : "center"
        style.width = "100%"
        style.height = "auto"
        style.maxWidth = maxWidth ? maxWidth + "rem" : "72rem"
        style.maxHeight = "none"
      }
    }

    async render () {
      // Wait until Elm has set all attributes (see <pdf-doc>)
      await Promise.resolve()
      const doc = docOf(this)
      const pageNum = Number.parseInt(this.getAttribute("page"), 10)
      if (!doc.id || !Number.isFinite(pageNum)) return

      const token = doc.id + "#" + pageNum
      if (this._renderedToken === token) return
      this._renderedToken = token

      try {
        const { pdf } = await doc.load()
        const page = await pdf.getPage(pageNum)
        // Render above CSS size so the page stays crisp when zoomed in, but
        // bound the resolution three ways so many pages can be mounted at
        // once: by device pixels, by longest side, and by a total canvas
        // budget shared across all the document's pages. Every page's canvas
        // stays mounted simultaneously, and browsers (notably WebKit) cap
        // total 2D-canvas backing-store memory per tab and silently blank the
        // least-recently-used canvases once that cap is exceeded — so without
        // the budget a long PDF loses arbitrary middle pages.
        const base = page.getViewport({ scale: 1 })
        const maxSide = 2400
        // ~160 MB of RGBA backing store (4 bytes/pixel) across all pages,
        // comfortably under the typical per-tab cap.
        const totalPixelBudget = 40_000_000
        const count = Math.max(
          1,
          Number.parseInt(this.getAttribute("count"), 10) || 1
        )
        const budgetScale =
          Math.sqrt(totalPixelBudget / count / (base.width * base.height))
        const scale = Math.min(
          2 * (window.devicePixelRatio || 1),
          maxSide / Math.max(base.width, base.height),
          budgetScale
        )
        const viewport = page.getViewport({ scale })
        const canvas = document.createElement("canvas")
        canvas.width = viewport.width
        canvas.height = viewport.height
        await page.render({
          canvasContext: canvas.getContext("2d"),
          viewport
        }).promise
        // Another page was requested in the meantime
        if (this._renderedToken !== token) return
        this.canvas = canvas
        this.styleCanvas()
        this.replaceChildren(canvas)
      }
      catch (error) {
        if (this._renderedToken !== token) return
        this._renderedToken = null
        console.error("pdf-page: failed to render", doc.url, pageNum, error)
        const message = document.createElement("p")
        message.textContent = "Could not render PDF page"
        message.style.fontFamily = "sans-serif"
        message.style.padding = "1rem"
        this.replaceChildren(message)
      }
    }
  })
}

// Metronome as a custom element: Elm mounts it to start ticking and
// unmounts it to stop, so it can never outlive the play view.
if (!customElements.get("metronome-player")) {
  customElements.define("metronome-player", class extends HTMLElement {
    static get observedAttributes () {
      return ["bpm"]
    }

    get bpm () {
      const value = Number.parseInt(this.getAttribute("bpm"), 10)
      return Number.isFinite(value) && value > 0 ? value : 90
    }

    connectedCallback () {
      this.metronome = new Metronome(this.bpm)
    }

    attributeChangedCallback () {
      this.metronome?.setBpm(this.bpm)
    }

    disconnectedCallback () {
      this.metronome.stop()
      this.metronome = null
    }
  })
}

// Plays the MIDI files of a LilyPond file at `bpm` beats per minute. Like
// the metronome, Elm mounts it to start playing and unmounts it to stop.
// If the tempo is changed, it continues at the same place of the music.
// A cursor shows on the pages what is played.
// Dispatches "ended" at the end, or if the file cannot be played.
if (!customElements.get("midi-player")) {
  customElements.define("midi-player", class extends HTMLElement {
    static get observedAttributes () {
      return ["bpm"]
    }

    async connectedCallback () {
      // Wait until Elm has set all attributes (see <pdf-doc>)
      await Promise.resolve()
      try {
        const { midis, timelines } = await docOf(this).load()
        // Stopped while the file was loading
        if (!this.isConnected) return
        this.midis = midis
        this.timelines = timelines
        this.cursor = new PlaybackCursor()
        this.play()
        this.updateCursor()
      }
      catch (error) {
        console.error("midi-player: failed to play", error)
        this.dispatchEvent(new CustomEvent("ended"))
      }
    }

    attributeChangedCallback () {
      if (this.playback) this.play()
    }

    disconnectedCallback () {
      this.playback?.stop()
      this.playback = null
      cancelAnimationFrame(this.frame)
      this.cursor?.remove()
    }

    updateCursor () {
      if (!this.playback) {
        this.cursor.remove()
        return
      }
      const { index, seconds } = this.playback.position
      const timeline = this.timelines[index]
      this.cursor.show(timeline ? placeAt(timeline, seconds * this.factor) : null)
      this.frame = requestAnimationFrame(() => this.updateCursor())
    }

    /** Starts playing, or continues with the current tempo */
    play () {
      const fileBpm = readBpm(this.midis[0])
      const bpm = Number.parseInt(this.getAttribute("bpm"), 10)
      // All scores are sped up alike, so their tempos keep their relation.
      // Elm only knows the rounded tempo of the file.
      const factor =
        bpm > 0 && bpm !== Math.round(fileBpm) ? bpm / fileBpm : 1
      const position = this.playback?.position
      const from = position && {
        index: position.index,
        seconds: position.seconds * this.factor / factor,
      }
      this.factor = factor
      this.playback = playMidis({
        midis: this.midis.map((midi) => scaleTempo(midi, factor)),
        timelines: this.timelines,
        factor,
        from,
        align: alignToMetronome,
        onEnded: () => {
          this.playback = null
          this.dispatchEvent(new CustomEvent("ended"))
        },
      })
    }
  })
}

export const flags = ({ env }) => {
  const stored = window.localStorage.colorPref
  const colorPref = stored != null && stored !== ""
    ? JSON.parse(stored)
    : "auto"

  // Play view settings, keyed by reading direction and song id
  // (e.g. "h:42" / "v:42")
  let songSettings = null
  try {
    songSettings = JSON.parse(window.localStorage.songSettings || "null")
    if (!songSettings) {
      // Migrate settings from before the vertical view had its own:
      // they were keyed by song id and only applied horizontally
      const legacy = JSON.parse(
        window.localStorage.horizontalSongSettings || "{}"
      )
      songSettings = Object.fromEntries(
        Object.entries(legacy).map(([songId, settings]) =>
          ["h:" + songId, settings]
        )
      )
    }
  }
  catch (error) {
    // Corrupt data must not break startup; Elm falls back to defaults
    songSettings = {}
  }

  return {
    readonlyId: JSON.parse(window.localStorage.readonlyId || null),
    colorPref: colorPref,
    systemDark: darkQuery.matches,
    songSettings: songSettings,
    preferredPart: JSON.parse(window.localStorage.preferredPart || null)
  }
}

export const onReady = ({ env, app }) => {
  if (app.ports && app.ports.sendToLocalStorage) {
    app.ports.sendToLocalStorage.subscribe(({ key, value }) => {
      window.localStorage[key] = JSON.stringify(value)
    })
  }

  if (app.ports && app.ports.navigateBack) {
    app.ports.navigateBack.subscribe(({ fallbackUrl }) => {
      // A tab opened directly on the current page has no entry to go
      // back to, so it is sent to the fallback URL instead
      if (window.history.length > 1) {
        window.history.back()
      }
      else {
        window.location.href = fallbackUrl
      }
    })
  }

  if (app.ports && app.ports.systemDarkChanged) {
    const notify = event => app.ports.systemDarkChanged.send(event.matches)
    if (darkQuery.addEventListener) {
      darkQuery.addEventListener("change", notify)
    }
    else if (darkQuery.addListener) {
      darkQuery.addListener(notify)
    }
  }

  // Translate vertical wheel input into horizontal scroll
  // for containers marked with data-scroll-direction="horizontal".
  document.addEventListener("wheel", (event) => {
    let element = event.target
    while (element && element !== document.body) {
      if (element.dataset
          && element.dataset.scrollDirection === "horizontal") {
        if (Math.abs(event.deltaY) > Math.abs(event.deltaX)) {
          event.preventDefault()
          element.scrollLeft += event.deltaY
        }
        return
      }
      element = element.parentElement
    }
  }, { passive: false })
}
