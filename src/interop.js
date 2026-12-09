import * as pdfjsLib from "pdfjs-dist"
import PdfWorker from "pdfjs-dist/build/pdf.worker.min.mjs?worker"
import LilyTubWorker from "./lilytub-worker.js?worker"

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

/** Engraves the bytes of a LilyPond file to PDF and returns the PDF's
 * bytes. Errors and warnings of the run are logged to the console. */
function engraveLilyPond (source) {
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
    lilyTubRuns.set(id, ({ error, exitCode, pdf, log }) => {
      if (error) {
        reject(new Error(error))
        return
      }
      if (exitCode !== 0) console.warn("LilyTub:\n" + log.join("\n"))
      // LilyPond still writes a PDF for many erroneous scores
      if (pdf) resolve(pdf)
      else reject(new Error("LilyTub wrote no PDF (exit code " + exitCode + ")"))
    })
    lilyTubWorker.postMessage({ id, source }, [source.buffer])
  })
}

async function loadLilyPondAsPdf (url) {
  const response = await fetch(url)
  if (!response.ok) {
    throw new Error("Cannot load " + url + ": HTTP " + response.status)
  }
  const source = new Uint8Array(await response.arrayBuffer())
  return pdfjsLib.getDocument({ data: await engraveLilyPond(source) }).promise
}

// PDFs are loaded once per URL and shared between the page-count lookup
// and the per-page <pdf-page> elements, so the document is only fetched
// and parsed a single time. With `source` "ly", the URL points to a
// LilyPond file, which is engraved to a PDF first.
const pdfDocCache = new Map()
function loadPdf (url, source) {
  if (!pdfDocCache.has(url)) {
    pdfDocCache.set(
      url,
      source === "ly"
        ? loadLilyPondAsPdf(url)
        : pdfjsLib.getDocument({ url }).promise
    )
  }
  return pdfDocCache.get(url)
}

// Loads a PDF only to report its page count back to Elm via a "numpages"
// event, so Elm can then mount one <pdf-page> per page. Renders nothing.
if (!customElements.get("pdf-doc")) {
  customElements.define("pdf-doc", class extends HTMLElement {
    static get observedAttributes () {
      return ["url", "source"]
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
      const url = this.getAttribute("url")
      if (!url || this._loadedUrl === url) return
      this._loadedUrl = url
      let numPages = 0
      try {
        const pdf = await loadPdf(url, this.getAttribute("source"))
        numPages = pdf.numPages
      }
      catch (error) {
        // A failed load must not be cached, so it can be retried
        pdfDocCache.delete(url)
        this._loadedUrl = null
        numPages = 0
        console.error("pdf-doc: failed to load", url, error)
      }
      this.dispatchEvent(
        new CustomEvent("numpages", { detail: { numPages } })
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
        "url", "source", "page", "count", "direction", "max-width",
        "multipage", "center"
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
      const url = this.getAttribute("url")
      const pageNum = Number.parseInt(this.getAttribute("page"), 10)
      if (!url || !Number.isFinite(pageNum)) return

      const token = url + "#" + pageNum
      if (this._renderedToken === token) return
      this._renderedToken = token

      try {
        const pdf = await loadPdf(url, this.getAttribute("source"))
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
        this.canvas = canvas
        this.styleCanvas()
        this.replaceChildren(canvas)
      }
      catch (error) {
        this._renderedToken = null
        console.error("pdf-page: failed to render", url, pageNum, error)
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
// unmounts it to stop, so playback can never outlive the play view.
// Clicks are scheduled ahead of time via the Web Audio API because
// JS timers alone are too imprecise for a steady beat.
if (!customElements.get("metronome-player")) {
  customElements.define("metronome-player", class extends HTMLElement {
    get bpm () {
      const value = Number.parseInt(this.getAttribute("bpm"), 10)
      return Number.isFinite(value) && value > 0 ? value : 90
    }

    connectedCallback () {
      this.audioCtx = new AudioContext()
      // The element is mounted as a result of a click,
      // so resuming is permitted by autoplay policies
      this.audioCtx.resume()
      this.nextTickTime = this.audioCtx.currentTime + 0.1
      this.timer = setInterval(() => this.scheduleTicks(), 25)
    }

    disconnectedCallback () {
      clearInterval(this.timer)
      this.audioCtx.close()
    }

    scheduleTicks () {
      const lookahead = 0.1 // seconds
      while (this.nextTickTime < this.audioCtx.currentTime + lookahead) {
        this.click(this.nextTickTime)
        this.nextTickTime += 60 / this.bpm
      }
    }

    click (time) {
      const oscillator = this.audioCtx.createOscillator()
      const gain = this.audioCtx.createGain()
      oscillator.frequency.value = 1000
      gain.gain.setValueAtTime(1, time)
      gain.gain.exponentialRampToValueAtTime(0.001, time + 0.05)
      oscillator.connect(gain)
      gain.connect(this.audioCtx.destination)
      oscillator.start(time)
      oscillator.stop(time + 0.05)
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
    songSettings: songSettings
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
