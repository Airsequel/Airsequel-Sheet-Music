// Relates the MIDI files of a LilyPond file to its pages: where the beats
// are, and which place on the pages is played when.
// Has no browser-only dependencies, so it can also run in Node.

import { readTempoMap } from "./midi.js"

/** LilyPond code to be included before a score, which writes to `path`
 * what `readTimelines` needs, as lines of tab separated values:
 *
 * midi                            the following lines are on the next MIDI file
 *   step MAIN GRACE               the moments at which something happens
 *   measure START                 the start of the current measure
 *   played WHEN ORIGIN            a note or rest is played
 * page WIDTH HEIGHT               the following lines are on the next page
 *   system SCORE TOP BOTTOM RIGHT the extent of a system's staves
 *   head WHEN LEFT RIGHT ORIGIN   a note head or rest in it
 *   bar-rest WHEN X X ORIGIN      a rest for whole measures, which is centered
 *                                 in them, so X is where they start
 *
 * Moments are in whole notes ("3/8"), and an origin is the place in the
 * source that a note or rest comes from. */
export const timingCode = (path) => String.raw`
#(define timing-lines '())
#(define (timing-add! . items)
   (set! timing-lines (cons items timing-lines)))
#(define (timing-write!)
   (let ((port (open-file "${path}" "a")))
     (for-each
      (lambda (items)
        (display (string-join
                  (map (lambda (item)
                         (if (string? item) item (number->string item)))
                       items)
                  "\t")
                 port)
        (newline port))
      (reverse timing-lines))
     (set! timing-lines '())
     (close-port port)))
#(define (timing-origin event)
   (let ((origin (and (ly:stream-event? event)
                      (ly:event-property event 'origin #f))))
     (and (ly:input-location? origin)
          (string-join (map (lambda (item) (format #f "~a" item))
                            (ly:input-file-line-char-column origin))
                       ":"))))
#(define (timing-performer context)
   (let ((last-start #f)
         (origins '()))
     (define (hear event)
       (let ((origin (timing-origin event)))
         (if origin (set! origins (cons origin origins)))))
     (make-performer
      ((initialize performer) (timing-add! "midi"))
      (listeners
       ((note-event performer event) (hear event))
       ((rest-event performer event) (hear event))
       ((multi-measure-rest-event performer event) (hear event)))
      ((stop-translation-timestep performer)
       (let* ((now (ly:context-current-moment context))
              (main (ly:moment-main now))
              (grace (ly:moment-grace now))
              (position (ly:context-property context 'measurePosition #f))
              (start (and position (- main (ly:moment-main position)))))
         (timing-add! "step" main grace)
         (if (and start (not (equal? start last-start)))
             (begin
              (set! last-start start)
              (timing-add! "measure" start)))
         (if (zero? grace)
             (for-each (lambda (origin) (timing-add! "played" main origin))
                       origins))
         (set! origins '())))
      ((finalize performer) (timing-write!)))))
#(define (timing-pages layout pages)
   (define scores (make-hash-table))
   (define (dimension name) (ly:output-def-lookup layout name))
   (define (has-interface? interface)
     (lambda (grob) (memq interface (ly:grob-interfaces grob))))
   (define (score-number system)
     (let ((root (or (ly:grob-original system) system)))
       (or (hashq-ref scores root)
           (let ((number (hash-count (const #t) scores)))
             (hashq-set! scores root number)
             number))))
   (define (add-head! system grob x)
     (let* ((bar-rest? (ly:spanner? grob))
            (item (if bar-rest? (ly:spanner-bound grob LEFT) grob))
            (column (and (ly:item? item) (ly:item-get-column item)))
            (when (and (ly:grob? column) (ly:grob-property column 'when #f)))
            (origin (timing-origin (ly:grob-property grob 'cause #f)))
            (own-extent (if (ly:item? item)
                            (ly:grob-extent item system X)
                            empty-interval))
            (extent (if bar-rest?
                        (cons (cdr own-extent) (cdr own-extent))
                        own-extent)))
       (if (and origin
                (ly:moment? when)
                (zero? (ly:moment-grace when))
                (interval-sane? own-extent))
           (timing-add! (if bar-rest? "bar-rest" "head") (ly:moment-main when)
                        (+ x (car extent)) (+ x (cdr extent)) origin))))
   (define (add-system! line offset)
     (let ((system (ly:prob-property line 'system-grob #f)))
       (if (ly:grob? system)
           (let* ((extra (ly:prob-property line 'extra-offset '(0 . 0)))
                  (own-offset (ly:prob-property line 'Y-offset #f))
                  (x (+ (dimension 'left-margin)
                        (ly:prob-property line 'X-offset 0)
                        (car extra)))
                  (y (+ (dimension 'top-margin)
                        (if (number? own-offset) own-offset offset)
                        (cdr extra)))
                  (grobs (ly:grob-array->list
                          (ly:grob-object system 'all-elements)))
                  (staves (filter (has-interface? 'staff-symbol-interface)
                                  grobs))
                  (extents (lambda (axis)
                             (map (lambda (staff)
                                    (ly:grob-extent staff system axis))
                                  staves))))
             (if (pair? staves)
                 (begin
                  (timing-add! "system" (score-number system)
                               (- y (apply max (map cdr (extents Y))))
                               (- y (apply min (map car (extents Y))))
                               (+ x (apply max (map cdr (extents X)))))
                  (for-each
                   (lambda (grob)
                     (if (or ((has-interface? 'note-head-interface) grob)
                             ((has-interface? 'rest-interface) grob))
                         (add-head! system grob x)))
                   grobs)))))))
   (for-each
    (lambda (page)
      (timing-add! "page" (dimension 'paper-width) (dimension 'paper-height))
      (for-each add-system!
                (ly:prob-property page 'lines)
                (ly:prob-property page 'configuration)))
    pages)
   (timing-write!))
\midi { \context { \Score \consists #timing-performer } }
\paper { page-post-process = #timing-pages }
`

/** "3/8" -> 0.375 */
function fraction (text) {
  const [numerator, denominator = "1"] = text.split("/")
  return Number(numerator) / Number(denominator)
}

function parse (text) {
  const midis = []
  const systems = []
  let page = null
  let pageIndex = -1
  for (const line of text.split("\n")) {
    const [kind, ...values] = line.split("\t")
    const midi = midis.at(-1)
    if (kind === "midi") {
      midis.push({ start: null, end: 0, measures: [], played: [] })
    }
    else if (kind === "step") {
      // LilyTub gives grace notes 9/40 of their length
      const when = fraction(values[0]) + fraction(values[1]) * 9 / 40
      midi.start ??= when
      midi.end = when
    }
    else if (kind === "measure") {
      const start = fraction(values[0])
      // With grace notes, the length of a pickup is only known after them
      while (midi.measures.at(-1) >= start) midi.measures.pop()
      midi.measures.push(start)
    }
    else if (kind === "played") {
      midi.played.push({ when: fraction(values[0]), origin: values[1] })
    }
    else if (kind === "page") {
      page = { width: Number(values[0]), height: Number(values[1]) }
      pageIndex++
    }
    else if (kind === "system") {
      const [score, top, bottom, right] = values.map(Number)
      systems.push({
        score,
        page: pageIndex,
        // As fractions of the page
        top: top / page.height,
        bottom: bottom / page.height,
        right: right / page.width,
        heads: [],
      })
    }
    else if (kind === "head" || kind === "bar-rest") {
      systems.at(-1).heads.push({
        when: fraction(values[0]),
        left: Number(values[1]) / page.width,
        right: Number(values[2]) / page.width,
        origin: values[3],
        isBarRest: kind === "bar-rest",
      })
    }
  }
  return { midis, systems }
}

/** The moments of the beats, counted from the start of each measure */
function beatsOf ({ start, end, measures }, beatLengthAt) {
  const beats = []
  const epsilon = 1e-6
  const starts = measures.length > 0 ? measures : [start]
  // A pickup's beats are counted backwards from the first measure
  const length = beatLengthAt(start)
  for (let beat = starts[0] - length; beat > start - epsilon; beat -= length) {
    beats.unshift(beat)
  }
  starts.forEach((measure, index) => {
    const measureEnd = starts[index + 1] ?? Math.max(end, measure + epsilon * 2)
    const length = beatLengthAt(Math.max(start, measure))
    for (let n = 0; measure + n * length < measureEnd - epsilon; n++) {
      if (measure + n * length > start - epsilon) beats.push(measure + n * length)
    }
  })
  return beats
}

/** The places on the pages at which the notes of a MIDI file are printed,
 * as `{ when, system, x }`.
 *
 * Played and printed notes are matched by the place in the source they come
 * from, as their moments differ when repeats are played out, and as a file
 * can have separate scores for the pages and for the sound. */
function placesOf ({ played, end }, systems, usedScores) {
  const columns = new Map() // By score and moment
  const headsByOrigin = new Map()
  for (const system of systems) {
    for (const { when, left, right, origin, isBarRest } of system.heads) {
      const key = system.score + " " + when
      const column = columns.get(key)
      // Notes and other rests are more precise than the start of a measure
      if (!column || (column.isBarRest && !isBarRest)) {
        columns.set(key, { system, left, right, isBarRest })
      }
      else if (column.system === system && column.isBarRest === isBarRest) {
        column.left = Math.min(column.left, left)
        column.right = Math.max(column.right, right)
      }
      if (!headsByOrigin.has(origin)) headsByOrigin.set(origin, [])
      headsByOrigin.get(origin)
        .push({ score: system.score, when, isBarRest })
    }
  }

  // The score with the most notes in common,
  // if possible one that no earlier MIDI file belongs to
  const common = new Map()
  for (const { origin } of played) {
    const scores =
      new Set((headsByOrigin.get(origin) ?? []).map(({ score }) => score))
    for (const score of scores) common.set(score, (common.get(score) ?? 0) + 1)
  }
  const [best] = [...common].sort(([a, countA], [b, countB]) =>
    countB - countA || usedScores.has(a) - usedScores.has(b) || a - b
  )
  if (!best) return []
  const score = best[0]
  usedScores.add(score)

  const whens = [...new Set(played.map(({ when }) => when))]
    .sort((a, b) => a - b)
  const playedAt = new Map(whens.map((when) => [when, []]))
  for (const { when, origin } of played) playedAt.get(when).push(origin)

  const places = []
  // How much later the music is played than printed.
  // It only changes where the music jumps, e.g. back for a repeat.
  let offset = 0
  for (const [index, when] of whens.entries()) {
    const offsets = playedAt.get(when)
      .flatMap((origin) => headsByOrigin.get(origin) ?? [])
      .filter((head) => head.score === score)
      .map((head) => when - head.when)
    if (offsets.length === 0) continue
    offset = offsets.reduce((nearest, candidate) =>
      Math.abs(candidate - offset) < Math.abs(nearest - offset)
        ? candidate
        : nearest
    )
    const printed = playedAt.get(when)
      .flatMap((origin) => headsByOrigin.get(origin) ?? [])
      .find((head) => head.score === score && when - head.when === offset)
    const addPlace = (printedWhen) => {
      const { system, left, right } = columns.get(score + " " + printedWhen)
      places.push({ when: printedWhen + offset, system, x: (left + right) / 2 })
    }
    addPlace(printed.when)

    // A rest for several measures (R1*8) is played once,
    // but printed in each of them
    const nextWhen = whens[index + 1] ?? end
    const restedMeasures = playedAt.get(when)
      .flatMap((origin) => headsByOrigin.get(origin) ?? [])
      .filter((head) =>
        head.score === score && head.isBarRest
          && head.when > printed.when && head.when + offset < nextWhen
      )
      .map((head) => head.when)
    for (const measure of [...new Set(restedMeasures)].sort((a, b) => a - b)) {
      addPlace(measure)
    }
  }
  return places
}

/** For each MIDI file, from what `timingCode` wrote:
 * `beats`: the times of its beats in seconds,
 * `places`: where its notes are printed, as `{ seconds, system, x }`,
 * sorted by time, where `system` is `{ page, top, bottom, right }`.
 * The index of the page starts at 0, positions are fractions of the page.
 * `end`: the time at which its music ends. */
export function readTimelines (text, midiFiles) {
  const { midis: parsed, systems } = parse(text)
  // If it is unknown what belongs to which file, there are no places, and
  // the beats are counted from the start of the file
  const midis = parsed.length === midiFiles.length
    ? parsed
    : midiFiles.map(() => ({ start: 0, end: 1, measures: [], played: [] }))
  const usedScores = new Set()
  return midis.map((midi, index) => {
    const { secondsAt, beatLengthAt } = readTempoMap(midiFiles[index])
    const seconds = (when) => secondsAt(when - midi.start)
    return {
      beats: beatsOf(midi, (when) => beatLengthAt(when - midi.start))
        .map(seconds),
      places: placesOf(midi, systems, usedScores)
        .map(({ when, system, x }) => ({ seconds: seconds(when), system, x })),
      end: seconds(midi.end),
    }
  })
}

/** Where the cursor is after `seconds`, as `{ system, x }`, or null if
 * unknown. It moves evenly from one note to the next, and to the end of the
 * system before the music goes on elsewhere. */
export function placeAt ({ places, end }, seconds) {
  const next = places.findIndex((place) => place.seconds > seconds)
  const index = next < 0 ? places.length - 1 : Math.max(0, next - 1)
  const from = places[index]
  if (!from) return null
  const to = places[index + 1]
  const goesOn = to && to.system === from.system && to.x > from.x
  const toX = goesOn ? to.x : from.system.right
  const duration = (to ? to.seconds : end) - from.seconds
  const progress = duration > 0
    ? Math.min(1, Math.max(0, (seconds - from.seconds) / duration))
    : 0
  return { system: from.system, x: from.x + (toX - from.x) * progress }
}
