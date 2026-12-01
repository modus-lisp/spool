# spool

A podcast client in pure Common Lisp — subscriptions, feed parsing, an episode cache, and
playback. No FFI: feeds are fetched over [weft](https://github.com/modus-lisp/weft)'s pure-CL
TLS and parsed by a feed-shaped XML reader; audio is decoded incrementally by
[reed](https://github.com/modus-lisp/reed). Live MP3 streams (Icecast / Shoutcast radio) play
through the same player.

Playback hands out a **source thunk** rather than owning an output device, so the same episode
object plays into a glass session mixer, an RTP sender, or a file — whoever pulls from it decides
where the audio goes. A paused player's thunk returns NIL ("nothing right now"), so pausing needs
no cooperation from whoever is listening.

```
spool          subscriptions, feeds, cache, playback, live radio
spool/glass    that audio into a glass session mixer, so every viewer of a session hears it
spool/desk     the client as a plain glass window (SPOOL.DESK:PODCASTS-APP), no McCLIM
```

| file | what |
|---|---|
| `src/xml.lisp` | `spool.xml`: a small XML reader for the shapes real feeds emit (CDATA, entities, DOCTYPE, namespaces) |
| `src/feed.lisp` | `spool.feed`: RSS and Atom into `feed` and `episode` structures; durations |
| `src/library.lisp` | subscriptions, playback positions and the episode cache, saved as one s-expression file, atomically |
| `src/play.lisp` | the player: an episode on disk as a reed source thunk; pause, seek, skip |
| `src/radio.lisp` | a live MP3 stream, decoded on a worker thread that shares nothing with the player |
| `src/glass.lisp` | `spool.glass`: attach the player to the session's mixer |
| `src/desk.lisp` | `spool.desk`: the window, drawn by hand into a glass framebuffer |

## Quick start

spool's dependencies are modus-lisp siblings (reed, weft, glass and theirs); check them out
beside this one, as `kiln sync` does.

```lisp
(asdf:load-system "spool")
(spool:subscribe "https://example.com/feed.xml")      ; fetch, parse, add to the library
(spool:episodes)                                      ; everything, newest first
(spool:download (first (spool:episodes)))             ; into the cache
(let ((p (spool:make-player)))
  (spool:play p (first (spool:episodes)))
  (spool:player-source p))                            ; the thunk a mixer pulls frames from

;; or on the box's speakers, through glass:
(asdf:load-system "spool/glass")
(spool.glass:ensure-playing (first (spool:episodes))) ; => :playing or :downloading
```

The library lives in `SPOOL_ROOT` when that is set, else `/mnt/lisp/spool/` when that volume
is mounted and writable, else `$XDG_CACHE_HOME/spool/` (or `~/.cache/spool/`). Bind
`spool:*library-root*` to point it elsewhere.

## Tests

```sh
bin/test        # about 2 seconds once compiled
```

`bin/test` runs `(asdf:test-system "spool")`: `inspect/spool-gate.lisp` checks the XML
reader, RSS and Atom against the fixtures in `inspect/fixtures/` (every shape in them is one
a real show emitted), the library in a temporary root, and the player's contract with a mixer.
No network, no audio. It is a Lisp file that runs on `$LISP` (default `sbcl`):
`LISP=modus bin/test`.

`inspect/desk-app-test.lisp` drives the `spool/desk` window headless and writes PNGs of it
through ImageMagick's `convert`, so it is run by hand, not by `bin/test`:

```sh
$LISP --non-interactive --load inspect/desk-app-test.lisp OUT-DIR
```

spool has no command of its own; it is a library and a window for glass's window manager.

## Status

Early. The systems load and the pieces above exist; treat the API as unsettled.

## License

MIT — see [LICENSE](LICENSE).
