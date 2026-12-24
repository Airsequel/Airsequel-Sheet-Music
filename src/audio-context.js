// The audio context shared by the metronome and the score player,
// so that both run on the same clock.

let context = null
let users = 0

/** Returns the running context. Each call must be followed by one of
 * `releaseContext` once the caller does not need it anymore. */
export function acquireContext () {
  context ??= new AudioContext()
  users++
  // Permitted by autoplay policies, as sound is always the result of a click
  context.resume()
  return context
}

export function releaseContext () {
  users--
  if (users === 0) context.suspend()
}
