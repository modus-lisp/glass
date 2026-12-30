;;;; glass.asd — a framebuffer + VNC (RFB) server in pure Common Lisp.

(asdf:defsystem :glass/fb
  :description "The pure display core: an in-memory framebuffer with clipped
drawing primitives.  Portable Common Lisp — no FFI, no sockets; the only platform
touch is an sb-thread lock that guards resize, feature-gated to a no-op where
sb-thread is absent.  This is the piece that drops onto modus on bare metal;
:glass adds the VNC/RFB transport on top, :glass/text adds scribe text."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ()
  :serial t
  :components ((:module "src" :serial t
                :components ((:file "packages")
                             (:file "wordlist")   ; BIP-39 words, for naming a session
                             (:file "record")
                             (:file "framebuffer")))))

(asdf:defsystem :glass/clipboard
  :description "The session's selection: one clipboard, written and read by
however many transports a session has.  Discrete where the mixer is streamed —
no clock, no ring of frames, one owned value and a change hook — and modelled on
X11's ownership rather than a bare string, so a late reader can be answered by
the owner (a provider thunk), a closing app can retract only ITS OWN selection,
and a transport can recognise its own writes and not echo them.  Deliberately
outside the transports, on the mixer's argument: a clipboard inside one transport
is one only that transport's clients can paste from, and the next transport grows
a second one that disagrees.  Pure CL, no dependencies; carries the Latin-1
conversion RFB's cut text needs, and the paste-as-keystrokes fallback that makes
paste work into apps that do not read a clipboard yet."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/fb")
  :serial t
  :components ((:module "src" :serial t :components ((:file "clipboard")))))

(asdf:defsystem :glass
  :description "A from-scratch VNC/RFB server in pure Common Lisp: an in-memory
framebuffer you draw into, exported over the RFB protocol so any VNC client can
view and interact with it.  Clean-room (RFC 6143) — no libvncserver, no FFI; the
only platform dependency is sb-bsd-sockets for the default transport.  Built to
give modus a remote display, developed and tested on SBCL first."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  ;; cl-transport carries the listeners now, and :glass takes ONLY that part of it.
  ;; cl-transport/listeners depends on nothing but sb-bsd-sockets, so glass stays free
  ;; of quicklisp -- cram and two SBCL contribs -- exactly as it was when it owned the
  ;; sockets itself.  Depending on the whole of cl-transport would have quietly put
  ;; usocket and bordeaux-threads under a display server.
  :depends-on ("glass/fb" "glass/clipboard" "cl-transport/listeners"
               "sb-bsd-sockets" "sb-posix" "cram")
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "perf")
     ;; socket before rfb: a wire is a TCP port OR a socket file only its owner can open,
     ;; and RFB is a stream protocol that cannot tell which it got.  sb-posix is here for
     ;; chmod/stat/unlink on the socket file — the access control IS the file mode.
     ;; socket.lisp moved to cl-transport/src/listeners.lisp; this borrows it back
     (:file "transports")
     (:file "rfb")
     (:file "zrle"))))
  :in-order-to ((test-op (test-op "glass/test"))))

(asdf:defsystem :glass/client
  :description "The other end of the wire: an RFB (VNC) CLIENT, so a glass desktop
can show another one.  Connects to a remote RFB server and keeps a local glass
framebuffer holding what it displays, forwarding keys and pointer events back — a
remote desktop reduced to the same (framebuffer + on-key + on-pointer) a terminal or
a browser already is, which is what lets a window manager host it as an ordinary
window.  Shares the server's ZRLE tables (read backwards) and cram's inflate,
continued across rectangles the way RFB's one persistent zlib stream needs.  No
McCLIM and no window-manager dependency: usable headless as a screen scraper or as
the measuring instrument in a bandwidth benchmark.  Carries no clipboard and no
audio across the boundary, deliberately."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass")
  :serial t
  :components ((:module "src" :serial t :components ((:file "rfb-client")))))

(asdf:defsystem :glass/remote-webrtc
  :description "Remote: another BOX's desktop as a window, reached as the phone reaches it --
a login link or an enrolled device key, a gift-wrapped offer over Nostr, WebRTC data channels
carrying RFB (glass-webrtc/dial) -- read by glass-client through its CONNECTOR.  A window-manager
app found by name (glass.wm's *WM-OPTIONAL-APPS*: \"Remote\"), so glass/wm does not depend on it."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "glass/text" "glass/client" "glass-webrtc/dial")
  :serial t
  :components ((:module "src" :serial t :components ((:file "remote-webrtc")))))

(asdf:defsystem :glass/vncauth
  :description "VNC Authentication (the RFB DES challenge/response) for glass's
server, via seal's DES.  OPTIONAL — core :glass carries no crypto dependency and
leaves *vnc-password* verification to a hook; loading this system installs the
verifier (so a set *vnc-password* is enforced) and pulls in seal."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "seal")
  :serial t
  :components ((:module "src" :serial t :components ((:file "vncauth")))))

(asdf:defsystem :glass/text
  :description "First-class text on a glass framebuffer, via scribe (fb-text) —
a real, anti-aliased, gamma-correct text primitive with no McCLIM dependency.
Kept separate so the core framebuffer + RFB server stay dependency-light."
  :depends-on ("glass/fb" "scribe")
  :serial t
  :components ((:module "src" :serial t :components ((:file "text") (:file "openlook") (:file "look")))))

(asdf:defsystem :glass/desk
  :description "A minimal desktop on a glass framebuffer with no McCLIM: windows you drag by the
title bar and close, raise on touch, and a root menu of applications.  Applications use the same
MAKE-FN contract as the full desktop's surface apps (the removed McCLIM desktop's REGISTER-APP :surface)."
  :depends-on ("glass/fb" "glass/text")
  :serial t
  :components ((:module "src" :serial t :components ((:file "desk")))))

(asdf:defsystem :glass/desk-apps
  :description "The desktop's standard applications -- Clock, Notes, Paint, Media -- as global
functions over the app contract both desktops host (glass/desk and glass/wm), and
*STANDARD-APPS*, the menu they make."
  :depends-on ("glass/desk" "glass/text")
  :serial t
  :components ((:module "src" :serial t :components (;; a railway station clock, to watch the frame rate by; the
                                                     ;; Clock's dial is drawn with its bars and discs
                                                     (:file "station-clock")
                                                     (:file "desk-apps")
                                                     ;; Media's Stations panel: internet radio
                                                     ;; through spool, found by name (no dependency)
                                                     (:file "media-radio")))))

(asdf:defsystem :glass/media-folder
  :description "What Media's folder tabs (Pictures, Documents) share: a folder never left for one
above it, a paged view of it, a worker thread of the tab's own fed a replacing wish list through
mailboxes (cooperative where there are no threads), and one file opened with Prev / Back / Next.
No decoder of its own: each tab brings one."
  :depends-on ("glass/desk-apps" "uiop")
  :serial t
  :components ((:module "src" :serial t :components ((:file "media-folder")))))

(asdf:defsystem :glass/media-pictures
  :description "Media's Pictures tab: a folder of images (GLASS_PICTURES, else ~/Pictures, else
Media's folder, never above it), a page of thumbnails, and one picture filling the tab with Prev /
Next / Back.  Decoded by pigment (pure-CL PNG, JPEG, GIF, WebP, SVG) on a thread of the tab's own,
never the window manager's.  MEDIA-APP finds it by name: without this system Media has no Pictures
tab and is otherwise unchanged."
  :depends-on ("glass/media-folder" "pigment")
  :serial t
  :components ((:module "src" :serial t :components ((:file "media-pictures")))))

(asdf:defsystem :glass/media-documents
  :description "Media's Documents tab: a folder of PDFs (GLASS_DOCUMENTS, else ~/Documents, else
Media's folder, never above it), a row per document with its first page, title and page count, and
one document read a page at a time with Prev / Back / Next.  Rendered by folio (pure-CL PDF) on a
thread of the tab's own, never the window manager's.  MEDIA-APP finds it by name: without this system
Media has no Documents tab and is otherwise unchanged."
  :depends-on ("glass/media-folder" "folio")
  :serial t
  :components ((:module "src" :serial t :components ((:file "media-documents")))))

(asdf:defsystem :glass/voice-apps
  :description "Speak and Listen as desk applications, with no McCLIM: a box to type into and a voice to say
it, and a box the ear fills.  They talk to *VOICE* and *EAR*, a small protocol whose default is the session's
own (glass/speech and glass/hearing, looked up by name, so neither is a dependency); a host with a voice of its
own -- the phone's platform speech -- installs that instead."
  :depends-on ("glass/desk-apps")
  :serial t
  :components ((:module "src" :serial t :components ((:file "voice-apps")))))

(asdf:defsystem :glass/mixer-desk
  :description "The Mixer as a desk application with no McCLIM (the McCLIM desktop's Mixer window, removed, drawn by
hand, as Speak and Listen are): each source's level, mute and gain; the session's level; the listeners."
  :depends-on ("glass/voice-apps" "glass/audio")
  :components ((:module "src" :serial t :components ((:file "mixer-desk")))))

(asdf:defsystem :glass/desk-serve
  :description "The desk served over RFB with a thread per concern: the calling thread is the
network (SERVE-MULTI, every viewer), a second thread composites the desk.  Input crosses as
messages, pixels through the shared screen framebuffer -- so it runs where threads share nothing
(modus) as well as on SBCL."
  :depends-on ("glass" "glass/desk-apps")
  :serial t
  :components ((:module "src" :serial t :components ((:file "desk-serve")))))

(asdf:defsystem :glass/web
  :description "The desk in a web browser: an RFB endpoint OPENER that answers HTTP -- the desk's
page and noVNC's files (vendored in glass-webrtc/novnc/) -- and carries RFB over an RFC 6455
WebSocket at /websockify, as a Gray stream, so the RFB server itself is untouched.  natrium
gives the handshake its SHA-1 and base64."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "natrium")
  :serial t
  :components ((:module "src" :serial t :components ((:file "web")
                                                     (:static-file "web/desk.html")))))

(asdf:defsystem :glass/wm-core
  :description "glass.wm's window manager alone -- the chrome, the windows, the menus, the
pointer and the tick -- with no server, no Lisp listener and no Terminal: what a host that draws
the screen itself embeds (a phone: vessel drives MAKE-WM / WM-POINTER / WM-TICK from its own
loop).  GLASS/WM is this plus SERVE-WM and the root menu's Lisp and Terminal."
  :depends-on ("glass" "glass/text")
  :serial t
  :components ((:module "src/wm" :serial t
                :components ((:file "package") (:file "chrome") (:file "workspace") (:file "wm") (:file "rack") (:file "capture")))))

(asdf:defsystem :glass/wm
  :description "The McCLIM desktop's window manager without McCLIM: OPEN LOOK chrome, raise and
focus, a drag that moves by CopyRect and goes wireframe when the link lags, resize, the root and
window menus -- surface windows only, served by SERVE-WM in SERVE-DESK's shape (a network thread
and one compositor thread that owns every window), so it runs on modus.  Cooperative SEATS: one
session of windows, a screen, pointer, focus, menu, clipboard and arrangement per person watching,
each seat a loopback RFB port of its own by key (WM-SEAT-PORT); the home seat is PORT.  Its
root menu adds a Lisp listener (glass/repl) and a Terminal (glass/term) to the desk's apps."
  :depends-on ("glass/wm-core" "glass/text" "glass/desk-apps" "glass/term" "glass/repl" "glass/web")
  :serial t
  :components ((:module "src/wm" :serial t :components ((:file "serve")))))

(asdf:defsystem :glass/wm-sound
  :description "The window manager's sound, with no thread of its own: the compositor mixes its
apps' sources on a clockless glass mixer, ticked by its loop, and the network thread serves the mix
as glass-audio/1 (SERVE-WM :AUDIO-PORT) -- START-AUDIO-STREAM's wire, so the WebRTC gateway hears
it as it heard the McCLIM desktop."
  :depends-on ("glass/wm" "glass/audio" "glass/audio-stream")
  :serial t
  :components ((:module "src/wm" :serial t :components ((:file "sound")))))

(asdf:defsystem :glass/audio
  :description "The session's sound: one mix, read by however many listeners a
session has.  Sources are reed source-thunks; the mix runs on its OWN 20 ms clock
(so no consumer's pull advances it under another consumer's feet) at native
48 kHz, and each subscriber gets a private cursor + resampler, so a WebRTC peer
at 8 kHz and a VNC client at 48 kHz hear the same mix.  Deliberately outside the
transports: a mixer inside one transport is a mixer only that transport's clients
can hear, and the next transport builds a second one."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/fb" "reed")
  :serial t
  :components ((:module "src" :serial t :components ((:file "audio")))))

(asdf:defsystem :glass/audio-stream
  :description "The session mix over a socket, for a listener in another process.  The desktop
runs the mixer; a WebRTC gateway, a recorder or another box cannot call MIXER-SUBSCRIBE across a
process boundary, so this serves one subscription per connection: a one-line self-describing
header, then 20 ms frames of signed 16-bit mono, one per period including silence.  Carries both
ends — START-AUDIO-STREAM to serve, MAKE-AUDIO-TAP to listen without blocking the consumer's
clock.  (An RFB QEMU-audio pseudo-encoding would let plain VNC clients hear the same mix; that
is a bigger change inside the framebuffer session, and this needs none of it.)"
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "glass/audio")
  :serial t
  :components ((:module "src" :serial t :components ((:file "audio-stream")))))

(asdf:defsystem :glass/mic
  :description "A microphone, as an object, with no wire under it.  The in-image half of audio IN,
and the mirror of what MIXER-SUBSCRIBE already was for audio OUT: ATTACH-MIC gives the session one,
MIC-PUSH feeds it, MIC-NEXT-FRAME reads it, and nothing in that requires a socket.

Split out of glass/mic-stream, which defined the microphone inside its transport -- so the only way
to have one was for something to dial in.  That was true while the only peer was a browser behind a
gateway; a viewer in the desktop's own process has no connection to accept, and would have had to
open a wire to itself for the object to exist."
  :depends-on ("glass/fb" "reed")
  :serial t
  :components ((:module "src" :serial t :components ((:file "mic")))))

(asdf:defsystem :glass/mic-stream
  :description "A peer's microphone over a socket, the other direction of :glass/audio-stream's
relationship and on its own port beside it: the desktop listens, whatever holds the peer (the
WebRTC gateway does) connects and pushes 20 ms frames, and the desktop converts them once — by
reed, per connection — to the rate its consumer wants.  Deliberately NOT on the session mixer: a
microphone in the mix would be played back out of the desktop's own audio and down the outbound
stream to the peer that said it.  Carries both ends — START-MIC-STREAM to receive, MAKE-MIC-SENDER
to push without ever blocking the caller's receive path — and depends on no recognizer, so a
desktop that cannot transcribe can still carry a microphone."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/mic" "glass" "glass/audio-stream")
  :serial t
  :components ((:module "src" :serial t :components ((:file "mic-stream")))))

(asdf:defsystem :glass/headset
  :description "One person's audio on a shared session: a mix of their own out (their selection
and their gains over the session's sources, composited on the one clock — never a second pull of
a source that can only be pulled once), their own microphone in, their own ear behind it, and the
keyboard their dictation types on.  The audio half of a SEAT, with no idea that McCLIM or RFB
exist: the ports are derived from the seat's screen port (5903 -> 5913 out, 5914 in), so the
primary seat's numbers are the ones a one-seat desktop has always served.  The ear and dictation
are looked up by name, so a desktop with no recognizer installed still gives every seat sound."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "glass/audio-stream" "glass/mic-stream")
  :serial t
  :components ((:module "src" :serial t :components ((:file "headset")))))

(asdf:defsystem :glass/speech
  :description "The desktop's voice: chord (a neural TTS engine, also pure Common Lisp) as one
long-lived source in the session mix.  SPEAK queues text and returns; a thread behind it
synthesizes at whatever pace it can and hands 48 kHz samples to a thunk that only copies, because
a frame is due every 20 ms and a sentence takes about a second to build.  OPTIONAL — like
:glass/vncauth, a desktop without it is a working desktop, and chord is a dependency only of this
system.  Every listener on the session hears it, since the source is on the session's mixer and
not inside one transport."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/audio" "chord")
  :serial t
  :components ((:module "src" :serial t :components ((:file "speech")))))

(asdf:defsystem :glass/hearing
  :description "The desktop's ear: stave (a streaming Zipformer recognizer, also pure Common
Lisp) as one sink on the session mix.  A thread pulls 16 kHz frames off the mixer, gates them on
level so silence costs nothing, and transcribes what is left; HEARING-TEXT is the running
transcript.  The mirror image of :glass/speech, wired to the same mixer from the other end —
which is why the desktop can hear its own voice, and why that is the demonstration rather than a
mistake, on a box whose only audio hardware is four HDMI playbacks.  OPTIONAL: stave is a
dependency only of this system."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/mic" "glass/audio" "stave")
  :serial t
  :components ((:module "src" :serial t :components ((:file "hearing")))))

(asdf:defsystem :glass/dictation
  :description "The ear as a keyboard: what the desktop hears, TYPED into whatever window has
focus.  Adds no input path — glass already has one in *KEY-INJECTOR*, which the RFB server fills
with its own key callback, so an injected key takes the identical route a client's keypress takes
(the WM's focused-surface rule, the terminal's pty write, the CLIM event queue) and nothing
downstream can tell the difference.  This is the wiring between that and the ear, and it is three
decisions: type only FINISHED utterances (a partial revises itself as audio arrives, and a
keystroke cannot be taken back), sentence-case on the way out (the recognizer emits bare
uppercase — HEARING-TEXT goes on saying what it really said, and only the typed copy is prettied
up), and go deaf while the desktop's own voice is talking.  That last one is why this is a system
and not three lines: an ear on the session mix hears the session's speaker, which is a
demonstration right up until it is typing, and then it is a loop."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/hearing" "glass/clipboard")
  :serial t
  :components ((:module "src" :serial t :components ((:file "dictation")))))

(asdf:defsystem :glass/nostr
  :description "The desktop's own identity, and the terminals it trusts: the box's Nostr key, the
enrolment store, login-token mint/verify, the `link'/`devices'/`revoke'/`help' command surface over
NIP-59 gift-wrapped DMs, and an admission service on a socket beside the screen (5903 -> 5915) for
the transports that carry people to it.  Same argument as :glass/audio-stream one port down — WHO
MAY OPEN THIS DESKTOP is a property of the desktop, not of whichever wire somebody arrived on, and
an authorization store inside one transport is one only that transport can answer from, which the
next transport then copies.  Carries both ends: START-SESSION-NOSTR to serve, and ADMISSION-ADMIT /
ADMISSION-DEVICES / ADMISSION-ALLOWED-P / ADMISSION-REVOKE for the process that asks.  OPTIONAL, so
core glass carries no crypto and no relay client: cl-nostr is a dependency of this system alone, and
a desktop without it starts exactly as before and simply admits nobody of its own accord."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "cl-nostr" "natrium" "bobbin")
  :serial t
  :components ((:module "src" :serial t :components ((:file "nostr")))))

(asdf:defsystem :glass/site
  :description "The box publishes its own client, in the image that mints links to it.  A login
link is a token AND a URL; the token was minted here and the URL was minted in another process and
carried over in an environment variable, so the day the DM bot moved into the desktop it froze —
the site was serving /k42.html while the desktop handed out a /k27.html from weeks before, on a
gateway host that had been stale all week.  That is not a bad value, it is publishing and minting
being different processes coordinating through a file.  PUBLISH-SITE (CL-NOSTR.NSITE underneath)
sets *LOGIN-URL-BASE* in the same call that published the manifest, with nothing between them but
a variable reference, so there is no reader left to go stale.  SEPARATE FROM :glass/nostr on
purpose: this system is the only thing that touches the SITE key — the authority to replace every
page served at that npub — and the WebRTC gateway loads :glass/nostr for the client half of
admission.  A system boundary is the only thing that reliably keeps code out of an image."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass/nostr" "cl-nostr" "natrium/gossamer")   ; the site key lives in gossamer memory
  :serial t
  :components ((:module "src" :serial t :components ((:file "site")))))

(asdf:defsystem :glass/term
  :description "A terminal emulator on glass: a real PTY + shell, an ANSI/VT
parser, and a character grid rendered with scribe, served over VNC.  No xterm,
no X.  (sb-ext:run-program + one winsize ioctl are the platform seam.)"
  ;; sb-posix for the pty's termios: SBCL knows the ioctl numbers and the struct
  ;; layout per platform, which the hand-rolled version in term.lisp did not — it
  ;; carried Linux's and so gave macOS a terminal with no echo.
  :depends-on ("glass" "glass/text" "scribe" "sb-posix")
  :serial t
  :components ((:module "src" :serial t :components ((:file "term") (:file "term-pty")))))

(asdf:defsystem :glass/repl
  :description "The terminal with a Lisp listener on the other end instead of a
shell: REPL-APP, a window that edits a line and sends each form to a listener on
the image's main thread (RUN-LISTENER), by messages -- share-nothing, so it runs
on modus.  glass/term's grid, VT parser and scribe rendering draw it."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("glass" "glass/term")   ; sb-gray is in SBCL itself (and modus), not a module
  :serial t
  :components ((:module "src" :serial t :components ((:file "repl")))))

(asdf:defsystem :glass/test
  :description "Self-test for glass: an RFB client that drives the server.  Uses
chipz as an independent inflate oracle for the ZRLE stream (cram compresses;
a different library decompresses — a real cross-check)."
  ;; ...and everything test/suite.lisp's scripts load, so this image compiles it once and
  ;; the scripts, each in its own process, only load fasls.
  :depends-on ("glass" "chipz" "glass/client" "glass/text" "glass/desk" "glass/term"
               "glass/wm" "glass/wm-sound" "glass/mixer-desk" "glass/audio" "glass/mic"
               "glass/headset" "glass/hearing" "glass/speech" "glass/nostr" "glass/site" "zpng")
  :serial t
  :components ((:module "test" :serial t :components ((:file "oracle")
                                                      (:file "suite"))))
  ;; RUN signals an error on a failure: test-op ignores what PERFORM returns.
  :perform (test-op (o c) (uiop:symbol-call '#:glass/suite '#:run)))
