// The bar that shows which place on the pages is being played.
// Drawn over the <canvas> of the <pdf-page> elements (see interop.js).

const overhang = 0.008 // Above and below the staves, as fraction of the page

export class PlaybackCursor {
  constructor () {
    // Covers the whole system, so that all of it is scrolled into view
    this.box = document.createElement("div")
    this.box.className = "playback-cursor"
    Object.assign(this.box.style, {
      position: "absolute",
      pointerEvents: "none",
      scrollMargin: "1rem",
    })
    this.bar = document.createElement("div")
    Object.assign(this.bar.style, {
      position: "absolute",
      top: "0",
      height: "100%",
      width: "4px",
      marginLeft: "-2px",
      borderRadius: "2px",
      background: "var(--playback-cursor, rgb(21 101 192 / 45%))",
    })
    this.box.append(this.bar)
    this.system = null
  }

  /** Shows the cursor at a place as returned by `placeAt` */
  show (place) {
    const page = place
      && document.querySelector(`pdf-page[page="${place.system.page + 1}"]`)
    const canvas = page?.querySelector("canvas")
    if (!canvas) {
      this.remove()
      return
    }

    // The page fits into the canvas element, which can be larger
    // (see `object-fit` in <pdf-page>)
    const { offsetWidth, offsetHeight } = canvas
    const scale =
      Math.min(offsetWidth / canvas.width, offsetHeight / canvas.height)
    const width = canvas.width * scale
    const height = canvas.height * scale
    const left = canvas.offsetLeft + (offsetWidth - width) / 2
    const top = canvas.offsetTop + (offsetHeight - height) / 2

    const { system, x } = place
    const systemTop = system.top - overhang
    Object.assign(this.box.style, {
      left: left + "px",
      width: width + "px",
      top: top + systemTop * height + "px",
      height: (system.bottom + overhang - systemTop) * height + "px",
    })
    this.bar.style.left = x * 100 + "%"

    if (this.box.parentNode !== page) page.append(this.box)
    if (this.system !== system) {
      this.system = system
      this.box.scrollIntoView(
        { behavior: "smooth", block: "nearest", inline: "nearest" }
      )
    }
  }

  remove () {
    this.box.remove()
    this.system = null
  }
}
