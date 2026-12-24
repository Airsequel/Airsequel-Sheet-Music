# Airsequel Sheet Music

Sheet music management app powered by Airsequel, Elm Land, and Tailwind.

<table>
  <tr>
    <td>
      <strong>Landing Page</strong>
      <br/>
      <br/>
      <img src="screenshots/2023-09-20_landing_page.png" />
    </td>
    <td>
      <strong>Song View</strong>
      <br/>
      <br/>
      <img src="screenshots/2023-09-20_song_view.png" />
    </td>
  </tr>
</table>

<div>
  <strong>Play View</strong>
  <br/>
  <br/>
  <img src="screenshots/2023-09-20_play_view_horizontal.png" />
</div>


## Development

```sh
make start
```

LilyPond (`.ly`) files are engraved to PDF in the browser
by the WebAssembly build of [LilyTub](https://github.com/ad-si/LilyTub).
`make start` and `make dist` build it from the tag set in the makefile
into `static/lilytub/`.
This needs Rust with the `wasm32-wasip1` and `wasm32-unknown-unknown` targets
(`rustup target add wasm32-wasip1 wasm32-unknown-unknown`).
The checkout and its build live in `~/.cache/airsequel-sheet-music/`.

In the play views, LilyPond files can be transposed
and, if their scores have a `\midi` block, played
with [Rumpl](https://github.com/ad-si/Rumpl).
A cursor shows what is being played,
and the metronome clicks on the beats of the score.
