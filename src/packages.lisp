;;;; packages.lisp — glass

(defpackage #:glass
  (:use #:cl)
  (:documentation
   "glass — a framebuffer and a from-scratch VNC/RFB server in pure Common Lisp.
    To glass is to see at a distance; a VNC server does exactly that — it exports a
    framebuffer so a remote client can view and drive it.  Draw into an in-memory
    FRAMEBUFFER with simple primitives, then SERVE it over RFB (RFC 6143) to any
    VNC client.  Clean-room, no FFI; sb-bsd-sockets is the only platform seam.
    Meant to give modus a display; grown and tested on SBCL first.")
  (:export
   ;; framebuffer
   #:make-framebuffer #:framebuffer #:framebuffer-p
   #:fb-width #:fb-height #:fb-pixels #:fb-resize
   #:*default-fb-format* #:fb-format #:fb-y #:fb-u #:fb-v #:fb-chroma-width #:fb-chroma-height
   #:fb-blit-clipped #:fb-blit-scaled-clipped #:fb-blend #:fb-video #:fb-show-video #:fb-get-keyed #:*video-plane-hook* #:*video-plane-place-hook* #:fb-xrgb-rect-i420 #:fb-xrgb-view #:fb-put-rgb8 #:*i420-row-xrgb-hook* #:fb-blit-yuv #:fb-i420-row-xrgb #:with-fb-locked #:fb-generation #:fb-touch
   #:fb-clip #:with-fb-clip #:with-fb-locked-or #:fb-frameno #:fb-damage #:fb-copy #:fb-mark-frame #:fb-take-frame #:fb-take-copy
   #:fb-put #:fb-get #:fb-fill #:fb-rect #:fb-tint #:fb-hline #:fb-vline #:fb-frame #:fb-blit #:fb-blit-scaled #:fb-blit-scaled-region #:fb-move-rect
   #:rgb #:+black+ #:+white+ #:+red+ #:+green+ #:+blue+
   #:+pixel-colour-space+
   ;; text (the :glass/text system; scribe-backed)
   #:fb-text #:text-width #:load-font #:default-font #:other-font #:*text-hinting* #:text-hinting #:with-own-glyph-cache #:text-ascent
   #:bitmap-font #:make-bitmap-font #:bitmap-font-p #:olgl
   ;; the look (look.lisp): what colours are for, and OPEN LOOK's parts
   #:kept #:keep-with #:*kept* #:*keep-fn*
   #:look #:look-series #:button-width #:use-look #:*look* #:*looks* #:relief-p #:fb-relief #:fb-plate #:fb-pane #:fb-groove #:fb-round #:fb-capsule #:fb-tri
   #:fb-button #:fb-choice #:fb-check #:fb-field #:fb-scrollbar #:+scrollbar-width+ #:fb-slider
   ;; server: (serve fb port &key on-key on-pointer on-resize name once wake)
   ;; naming things people say out loud (wordlist.lisp)
   #:word-name #:*wordlist*
   #:serve #:serve-one #:serve-single #:serve-multi #:serve-endpoints #:make-rfb-endpoint #:endpoint-viewers #:*desktop-name* #:make-wake #:wake-signal #:*owner-hooks* #:add-owner-hook #:remove-owner-hook #:run-owner-hooks
   ;; TRANSPORTS ARE NOT OURS ANY MORE.  Listeners, socket files, peer credentials and
   ;; the platform assumptions that come with them live in cl-transport now, beside DIAL
   ;; and EXPOSE, where "how do bytes travel" already lived.  None of it was ever about
   ;; pixels, and a window system owning it is how glass became the one repo here that
   ;; could not compile on Windows.
   ;;
   ;; They are imported into GLASS and re-exported by src/transports.lisp, NOT named
   ;; here: this file belongs to :glass/fb, the portable core that depends on nothing,
   ;; and naming them here would intern GLASS::OPEN-LISTENER as a different symbol from
   ;; CL-TRANSPORT:OPEN-LISTENER -- which is exactly the conflict IMPORT then signals.
   ;; VNC authentication (from-scratch DES); *vnc-password* nil = open, string = required.
   ;; A credential is per TRANSPORT (SERVE's :PASSWORD); *vnc-password* is what a transport
   ;; that named none inherits, and MAKE-VNC-CREDENTIAL mints one worth naming.
   #:*vnc-password* #:*legacy-vnc-auth* #:vnc-auth-response #:vnc-auth-verify
   #:make-vnc-credential #:vnc-auth-available-p #:effective-vnc-password
   #:+vnc-credential-alphabet+
   ;; clipboard (the :glass/clipboard system) — one session selection, many transports
   #:make-clipboard #:clipboard #:clipboard-p #:clipboard-own #:clipboard-set #:clipboard-text
   #:clipboard-disown #:clipboard-clear #:clipboard-owner #:clipboard-owner-name
   #:clipboard-serial #:clipboard-stamp #:clipboard-report
   #:clipboard-listen #:clipboard-unlisten
   #:session-clipboard #:*session-clipboard*
   #:latin1-bytes #:latin1-string #:clipboard-normalize-newlines
   #:*latin1-substitute* #:*max-cut-text*
   ;; paste's fallback consumer: type the selection into whatever has focus
   #:clipboard-paste #:paste-text #:paste-text-as-keys #:paste-keysyms
   #:*key-injector* #:*paste-key-delay* #:*paste-max-chars* #:*paste-chord*
   ;; RFB cut text (the transport half, in :glass)
   #:send-cut-text #:read-client-cut-text
   ;; audio (the :glass/audio system; reed-backed) — one bus of sources, a mix per listener
   #:make-mixer #:mixer #:mixer-p #:mixer-start #:mixer-stop #:mixer-tick #:mixer-report
   #:mixer-rate #:mixer-frame-samples #:mixer-seq #:mixer-level #:mixer-sinks #:mixer-late #:mixer-running
   #:mixer-output-latency
   #:mixer-add-source #:mixer-remove-source #:mixer-sources #:mixer-play #:audio-tone
   #:mixer-source #:mixer-source-p #:src-id #:src-name #:src-gain #:src-level #:src-frames #:src-audience
   #:mixer-subscribe #:mixer-unsubscribe #:sink #:sink-p #:sink-next-frame #:sink-source
   #:sink-rate #:sink-frames #:sink-drops #:sink-underruns #:sink-gain #:sink-mix #:sink-mixer
   #:sink-unsubscribe
   ;; one listener's composite of those sources — what a SEAT gets one of
   #:mix #:mix-p #:make-mix #:remove-mix #:as-mix #:mix-name #:mix-bus #:mix-seq #:mix-level
   #:mix-sinks #:mix-source-gain #:mix-mute #:mix-unmute #:mix-hears-p #:mix-report
   #:mixer-default-mix #:mixer-default #:mixer-mixes #:mixer-find-source #:mixer-capacity
   #:*mixer-rate* #:*mixer-frame-ms* #:session-mixer #:*session-mixer* #:mixer-add-file #:call-with-decoder-tables
   ;; the mix over a socket (the :glass/audio-stream system) — server and listener
   #:start-audio-stream #:stop-audio-stream #:audio-stream #:audio-stream-p #:audio-stream-report
   #:audio-stream-port #:audio-stream-mixer #:audio-stream-mix #:audio-stream-running
   #:*audio-stream-port*
   #:start-session-audio #:seat-audio-port #:seat-mic-port #:*session-audio-stream*
   #:*audio-port-offset* #:*mic-port-offset*
   #:make-audio-tap #:audio-tap #:audio-tap-p #:tap-next-frame #:tap-source #:tap-stop
   #:tap-report #:audio-tap-connected #:audio-tap-rate #:audio-tap-frames #:audio-tap-drops
   #:audio-tap-underruns #:audio-tap-reconnects
   ;; a peer's microphone, inbound (the :glass/mic-stream system) — receiver and sender
   #:start-mic-stream #:stop-mic-stream #:start-session-mic #:mic-stream #:mic-stream-p
   #:mic-stream-port #:mic-stream-report #:*mic-stream-port* #:*mic-rate* #:*mic-live-seconds*
   #:*mic-gap-frames* #:session-mic #:*session-mic-stream* #:stream-mic #:mic-stream-current
   #:mic #:mic-p #:make-mic #:mic-push #:attach-mic #:detach-mic #:*session-mic*
   #:*mic-provider* #:ensure-mic
   #:mic-next-frame #:mic-source #:mic-live-p #:mic-report #:mic-name #:mic-rate
   #:mic-frames #:mic-received #:mic-drops #:mic-underruns
   #:make-mic-sender #:mic-send #:mic-feed #:mic-sender-stop #:mic-sender-report
   #:mic-sender #:mic-sender-p #:mic-sender-connected #:mic-sender-sent #:mic-sender-dropped
   #:mic-sender-offered #:mic-sender-reconnects
   ;; one person's audio (the :glass/headset system) — the audio half of a SEAT
   #:headset #:make-headset #:stop-headset #:headset-report #:headset-listen
   #:headset-stop-listening #:headset-dictate #:headset-stop-dictating
   #:headset-name #:headset-mix #:headset-mixer #:headset-mic #:headset-ears #:headset-audio
   #:headset-dictation #:headset-injector #:headset-audio-port #:headset-mic-port
   #:headset-primary-p
   ;; the voice (the :glass/speech system; chord-backed) — one speaker on the session mix
   #:speak #:hush #:speaking-p #:make-speaker #:session-speaker #:stop-speaker #:speech-report
   #:speaker #:speaker-p #:*session-speaker* #:*speech-voice* #:speech-voice #:*speech-speed* #:speech-voices #:speech-options #:choose-speech-voice #:*speech-gain* #:*speech-gap-ms*
   ;; the ear (the :glass/hearing system; stave-backed) — one sink on the same mix
   #:start-listening #:stop-listening #:listening-p #:make-ears #:ears #:ears-p
   #:ear-mix #:ear-mic-stream #:ear-rec #:ear-listening-to
   #:hearing-text #:hearing-partial #:hearing-heard #:hearing-clear #:hearing-level
   #:hearing-ready-p #:hearing-listen #:hearing-unlisten
   #:hearing-report #:*session-ears* #:*hearing-models* #:hearing-models #:*hearing-rate* #:*hearing-threshold*
   #:*hearing-gap-seconds* #:*hearing-max-seconds* #:*hearing-preroll-seconds*
   #:*hearing-prefer-mic*
   ;; dictation (the :glass/dictation system) — the ear as a keyboard: finished utterances typed
   ;; into the focused window through the same *KEY-INJECTOR* a clipboard paste goes through
   #:start-dictation #:stop-dictation #:dictating-p #:dictation-text #:dictation-report
   #:*dictating* #:*dictation-tail-seconds* #:*dictation-typed* #:*dictation-muted*
   #:*dictation-last* #:*session-dictation*
   #:dictation #:dict-name #:dict-ear #:dict-injector #:dict-on #:dict-typed #:dict-muted
   #:dict-last
   ;; the box's identity and the terminals it trusts (the :glass/nostr system; cl-nostr-backed) —
   ;; the enrolment store, login tokens, the DM command surface, and the admission service a
   ;; transport asks instead of keeping a second copy of the answer
   #:*box-secret* #:box-identity-p #:box-pubkey #:box-npub #:unix-now
   ;; a SEAT's own npub — which PLACE this is, kept apart from who may sit in it
   #:seat-identity #:seat-identity-for #:seat-identity-known #:seat-identity-name
   #:seat-identity-pubkey #:seat-identity-npub #:seat-identity-secret
   #:list-seat-identities #:forget-seat-identity #:*seat-key-file* #:*seat-keys*
   ;; two TTLs and not one: a LINK is a credential in transit through a DM, a RENEWAL is one at
   ;; rest in a browser's localStorage, and they want opposite numbers
   #:*login-ttl* #:*renewal-ttl* #:mint-login-token #:verify-login-token #:login-token-status
   #:*nostr-allow* #:normalize-pubkey #:refresh-nostr-allow #:allowed-pubkey-p
   ;; the enrolment store: a RECORD per terminal, not a row — what admitted it, when, on whose
   ;; authority, and a state (:active / :expired / :revoked) with the time and cause of the
   ;; transition, so `revoke' marks instead of destroying the evidence it was performed for.
   ;; *AUDIT-RETENTION* is how long a settled record is kept, and zero really means nothing is.
   #:*enrolment-file* #:*enrolment-ttl* #:*enrolments* #:load-enrolments #:save-enrolments
   #:sync-enrolments #:enrol-device #:device-enrolled-p #:list-enrolments #:enrolment-count
   #:revoke-enrolments #:describe-enrolments #:describe-revoke #:describe-enrolment
   #:*audit-retention* #:audit-retained-p
   #:enrolment #:enrolment-pubkey #:enrolment-expiry #:enrolment-state #:enrolment-created
   #:enrolment-seen #:enrolment-via #:enrolment-nonce #:enrolment-issued #:enrolment-since
   #:enrolment-cause #:enrolment-live-p
   #:device-enrolment #:list-enrolment-records #:find-enrolments
   ;; what became of every code this box minted: redeemed (bound to the ONE key that traded it in),
   ;; superseded (a newer link for the same recipient), or pruned at expiry — so a successful login
   ;; means nobody else used that code, the honest retry still passes, and an untapped link stops
   ;; being live the moment it is unnecessary
   #:*login-code-file* #:login-code-file #:*login-codes* #:redeem-nonce #:record-mint
   #:login-code #:login-code-store #:code-nonce #:code-expiry #:code-state #:code-recipient
   #:code-redeemer #:code-minted #:code-settled #:code-table #:code-lock #:code-source #:code-mtime
   #:list-login-codes #:find-login-code #:login-code-count #:describe-login-codes #:code-live-p
   #:admit-peer #:parse-nostr-command #:nostr-command-reply #:*login-url-base*
   #:*session-commands*
   #:*turn-ice* #:login-link-fragment #:login-link-url
   #:*admission-port* #:*admission-port-offset* #:seat-admission-port #:*admission-host*
   #:*admission-timeout* #:admission-serve #:start-admission-service #:stop-admission-service
   #:admission-service #:admission-service-p #:admission-service-port #:admission-service-report
   #:admission-service-running #:*session-admission-service*
   #:admission-request #:admission-ping #:admission-admit #:admission-allowed-p
   #:admission-devices #:admission-records #:admission-revoke #:admission-mint
   #:*nostr-relays* #:*nostr-command-max-age* #:start-nostr-bot #:stop-nostr-bot
   #:nostr-bot #:nostr-bot-p #:nostr-bot-report #:nostr-bot-pubkey #:nostr-bot-npub
   #:nostr-bot-received #:nostr-bot-answered #:nostr-bot-denied #:nostr-bot-ignored
   #:*session-nostr-bot* #:start-session-nostr #:send-login-link
   #:nostr-bot-service #:nostr-bot-run #:nostr-bot-stopped-p #:nostr-owner-service #:*owner-timeout*
   ;; publishing the client this box hands out links to (the :glass/site system) — the OTHER half
   ;; of a login link, in the same image as the mint, because a URL carried between two processes
   ;; in an environment variable is a URL that freezes the day one of them moves
   #:*site-key-file* #:*site-url-file* #:*site-npub* #:site-secret #:site-identity-p #:site-npub
   #:*site-blossom* #:*site-relays* #:*site-lookup-relays* #:*site-gateway* #:*site-title*
   #:site-publication #:site-publication-npub #:site-publication-version #:site-publication-path
   #:site-publication-url #:site-publication-hash #:site-publication-at #:site-publication-report
   #:site-publication-problems #:*last-site-publication* #:site-report
   #:save-site-url #:load-site-url #:set-login-url-base #:site-link-path
   #:note-site-publication #:publish-site #:publish-site-file #:read-file-octets
   ;; standing perf counters (read a snapshot over the control socket)
   #:*perf-on* #:perf-reset #:perf-report #:perf-record-send #:perf-record-composite
   #:*send-lag* #:*send-queue*))

(defpackage #:glass-repl
  (:use #:cl)
  (:export #:repl-app #:*listener* #:make-listener #:run-listener #:listener-turn #:stop-listener
           #:listener-interrupt #:evaluate-text #:form-complete-p))
