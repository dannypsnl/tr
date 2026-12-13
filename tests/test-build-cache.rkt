#lang racket
(require "../private/build.rkt"
         "../private/config.rkt"
         "../private/metadata-store.rkt")

(define proj "/tmp/tr-test-build-cache")

(define (write-file! path . lines)
  (define dir (path-only path))
  (when dir (make-directory* dir))
  (call-with-output-file path #:exists 'replace
    (lambda (out) (for ([l lines]) (displayln l out)))))

(define (fresh-project!)
  (when (directory-exists? proj) (delete-directory/files proj))
  (make-directory* proj)
  (parameterize ([current-directory proj])
    (make-directory* "_build")
    (write-file! (build-path "site.rkt")
                 "#lang racket/base"
                 "(provide site)"
                 "(define site (hash 'domain \"example.com\" 'title \"T\" 'description \"D\" 'output-path \"_build\"))")
    (setup-config! "site.rkt")))

(define (build!)
  (parameterize ([current-directory proj])
    (define text (with-output-to-string (lambda () (search-and-build "content"))))
    (list->set (regexp-match* #px"generate (\\S+)\\.embed\\.html" text #:match-select cadr))))

(define (rebuilt? built addr) (set-member? built addr))

(define (build-into! out)
  (parameterize ([current-directory proj])
    (define cfg (format "site-~a.rkt" out))
    (write-file! (build-path cfg)
                 "#lang racket/base"
                 "(provide site)"
                 (format "(define site (hash 'domain \"example.com\" 'title \"T\" 'description \"D\" 'output-path ~s))" out))
    (setup-config! cfg))
  (build!))

(define (output-index out addr)
  (file->string (build-path proj out addr "index.html")))

(module+ test
  (require rackunit)

  (test-case "first build renders every card; an unchanged rebuild renders none"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha} @mention{b}")
      (write-file! (build-path "content" "post" "b.scrbl")
                   "@title{B}" "@date{2024-01-02}" "@p{beta}"))
    (define first (build!))
    (check-true (rebuilt? first "a"))
    (check-true (rebuilt? first "b"))
    (define second (build!))
    (check-equal? second (set) "nothing rebuilds when nothing changed"))

  (test-case "rewriting the metadata store row (content unchanged) does NOT rebuild"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha}"))
    (build!)
    (parameterize ([current-directory proj])
      (open-metadata-store!)
      (metadata-store-set! "a" (metadata-store-ref "a"))
      (close-metadata-store!))
    (check-equal? (build!) (set) "rewriting the store row with identical content must not trigger a rebuild"))

  (test-case "editing the scrbl rebuilds even when the metadata store row was touched after"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha}"))
    (build!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha edited}")
      (open-metadata-store!)
      (metadata-store-set! "a" (metadata-store-ref "a"))
      (close-metadata-store!))
    (check-true (rebuilt? (build!) "a")
                "content change must rebuild despite the store row being touched"))

  (test-case "changing an @included file rebuilds the card with the scrbl untouched"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha}" "@include{html/a.html}")
      (make-directory* (build-path "_tmp" "html"))
      (write-file! (build-path "_tmp" "html" "a.html") "<div>agda one</div>"))
    (build!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "_tmp" "html" "a.html") "<div>agda two</div>"))
    (check-true (rebuilt? (build!) "a")
                "regenerated Agda html invalidates the card (no Makefile rm -f needed)"))

  (test-case "changing a @tr/depends file rebuilds the card with the scrbl untouched"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha}" "@tr/depends{assets/anim.js}")
      (write-file! (build-path "assets" "anim.js") "console.log('one')"))
    (build!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "assets" "anim.js") "console.log('two')"))
    (check-true (rebuilt? (build!) "a")
                "editing the hand-authored asset invalidates the card even though it is never spliced into the scrbl"))

  (test-case "editing a child transcluded inside @tr/card rebuilds the parent"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "lc0.scrbl")
                   "@title{LC0}" "@date{2024-01-01}" "@p{child one}")
      (write-file! (build-path "content" "post" "lc1.scrbl")
                   "@title{LC1}" "@date{2024-01-01}" "@p{parent} @tr/card{@title{Local} @transclude{lc0}}"))
    (build!)
    (check-true (regexp-match? #rx"child one" (output-index "_build" "lc1")))
    (sleep 1)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "lc0.scrbl")
                   "@title{LC0}" "@date{2024-01-01}" "@p{child two}"))
    (check-true (rebuilt? (build!) "lc1"))
    (check-true (regexp-match? #rx"child two" (output-index "_build" "lc1"))))

  (test-case "editing a child transcluded inside a nested @tr/card rebuilds the parent"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "nz.scrbl")
                   "@title{NZ}" "@date{2024-01-01}" "@p{nested one}")
      (write-file! (build-path "content" "post" "na.scrbl")
                   "@title{NA}" "@date{2024-01-01}"
                   "@p{parent} @tr/card{@title{Outer} @tr/card{@title{Inner} @transclude{nz}}}"))
    (build!)
    (check-true (regexp-match? #rx"nested one" (output-index "_build" "na")))
    (sleep 1)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "nz.scrbl")
                   "@title{NZ}" "@date{2024-01-01}" "@p{nested two}"))
    (check-true (rebuilt? (build!) "na"))
    (check-true (regexp-match? #rx"nested two" (output-index "_build" "na"))))

  (test-case "editing a transcluded child updates the parent's output within one process"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "tc0.scrbl")
                   "@title{TC0}" "@date{2024-01-01}" "@p{embedded one}")
      (write-file! (build-path "content" "post" "tc1.scrbl")
                   "@title{TC1}" "@date{2024-01-01}" "@p{parent} @transclude{tc0}"))
    (build!)
    (check-true (regexp-match? #rx"embedded one" (output-index "_build" "tc1")))
    (sleep 1)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "tc0.scrbl")
                   "@title{TC0}" "@date{2024-01-01}" "@p{embedded two}"))
    (build!)
    (check-true (regexp-match? #rx"embedded two" (output-index "_build" "tc1"))))

  (test-case "editing a mentioned neighbor's title rebuilds the referrer"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "a.scrbl")
                   "@title{A}" "@date{2024-01-01}" "@p{alpha} @mention{b}")
      (write-file! (build-path "content" "post" "b.scrbl")
                   "@title{B}" "@date{2024-01-02}" "@p{beta}"))
    (build!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "b.scrbl")
                   "@title{B renamed}" "@date{2024-01-02}" "@p{beta}"))
    (define built (build!))
    (check-true (rebuilt? built "b") "b itself changed")
    (check-true (rebuilt? built "a")
                "a renders b's title in its Related section, so a must rebuild"))

  ;; NOTE: these two cases assert on rendered output *content*, so they use addrs
  ;; (sx/sy, rv) not built by any earlier case. produce-html renders an embed via
  ;; dynamic-rerequire, which caches a module by path for the lifetime of the
  ;; process and only re-instantiates it on a fresh load; reusing an addr a prior
  ;; case already loaded would yield an empty re-render here.

  (test-case "a second output target copies from the store instead of re-rendering"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "sx.scrbl")
                   "@title{SX}" "@date{2024-01-01}" "@p{alpha} @transclude{sy}")
      (write-file! (build-path "content" "post" "sy.scrbl")
                   "@title{SY}" "@date{2024-01-02}" "@p{beta one}"))
    (build-into! "_out1")
    (define out2 (build-into! "_out2"))
    (check-equal? out2 (set) "second target renders nothing; it copies from the store")
    (check-true (regexp-match? #rx"beta one" (output-index "_out2" "sy"))
                "_out2/sy/index.html was materialized from the store")
    (check-true (regexp-match? #rx"beta one" (output-index "_out2" "sx"))
                "_out2/sx/index.html (which transcludes sy) was materialized too"))

  (test-case "reverting a card materializes the earlier output from the store"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "rv.scrbl")
                   "@title{RV}" "@date{2024-01-01}" "@p{version one}"))
    (build!)
    ;; produce-html re-renders via dynamic-rerequire, which only reloads a module
    ;; when its source's modify-SECONDS advanced; a same-second rewrite would not
    ;; re-instantiate, so wait out the 1s resolution before the real edit.
    (sleep 1)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "rv.scrbl")
                   "@title{RV}" "@date{2024-01-01}" "@p{version two}"))
    (build!)
    (check-true (regexp-match? #rx"version two" (output-index "_build" "rv")))
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "rv.scrbl")
                   "@title{RV}" "@date{2024-01-01}" "@p{version one}"))
    (define built (build!))
    (check-equal? built (set) "revert hits the still-cached earlier entry, no re-render")
    (check-true (regexp-match? #rx"version one" (output-index "_build" "rv"))
                "on-disk output reverted to version one, not left at version two"))

  (test-case "an unchanged rebuild does not rewrite index.html (per-target stamp)"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "st.scrbl")
                   "@title{ST}" "@date{2024-01-01}" "@p{stamped}"))
    (build!)
    (define idx (build-path proj "_build" "st" "index.html"))
    (check-true (file-exists? (build-path proj "_build" "st" ".sig"))
                "a per-card stamp is written next to the output")
    (define mtime0 (file-or-directory-modify-seconds idx))
    (sleep 1) ; modify-seconds has 1s resolution; advance the clock past it
    (build!)
    (check-equal? (file-or-directory-modify-seconds idx) mtime0
                  "unchanged rebuild leaves index.html untouched (produce-index! skipped)"))

  (test-case "a deleted output re-materializes despite a matching stamp"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "hl.scrbl")
                   "@title{HL}" "@date{2024-01-01}" "@p{healed}"))
    (build!)
    (define idx (build-path proj "_build" "hl" "index.html"))
    (delete-file idx)
    (define built (build!))
    (check-equal? built (set) "still a store hit -- no re-render")
    (check-true (and (file-exists? idx) (regexp-match? #rx"healed" (output-index "_build" "hl")))
                "the missing index.html was regenerated"))

  (test-case "the embed is published for footers to fetch, and re-materializes if deleted"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "fa.scrbl")
                   "@title{FA}" "@date{2024-01-01}" "@p{from} @mention{fb}")
      (write-file! (build-path "content" "post" "fb.scrbl")
                   "@title{FB}" "@date{2024-01-01}" "@p{target body}"))
    (build!)
    (define embed (build-path proj "_build" "fb" "embed.html"))
    (check-true (regexp-match? #rx"target body" (file->string embed)))
    (check-true (regexp-match? #rx"<tr-lazy src=\"/fa/embed.html\">" (output-index "_build" "fb"))
                "the backlink is a lazy footer entry pointing at the published embed")
    (delete-file embed)
    (check-equal? (build!) (set) "still a store hit -- no re-render")
    (check-true (file-exists? embed) "the missing embed.html was republished"))

  (test-case "a shell-only config change (header) re-emits index.html without re-rendering any card"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "content" "post" "sh.scrbl")
                   "@title{SH}" "@date{2024-01-01}" "@p{shell}"))
    (build!)
    (check-true (regexp-match? #rx"link-home" (output-index "_build" "sh"))
                "the default header is tr's own « Home link")
    (parameterize ([current-directory proj])
      ; a distinct filename from "site.rkt", which dynamic-require has cached
      (write-file! (build-path "site-hdr.rkt")
                   "#lang racket/base"
                   "(require scribble/html)"
                   "(provide site)"
                   (string-append "(define site (hash 'domain \"example.com\" 'title \"T\" 'description \"D\""
                                  " 'output-path \"_build\" 'header (a 'href: \"/\" \"brand\")))"))
      (setup-config! "site-hdr.rkt"))
    (check-equal? (build!) (set) "a header-only change must not re-render any embed")
    (check-true (regexp-match? #rx"brand" (output-index "_build" "sh"))
                "index.html was re-emitted with the site's own header")
    (check-false (regexp-match? #rx"link-home" (output-index "_build" "sh"))
                 "the default « Home link is gone"))

  (test-case "site.rkt's extension-module is auto-required into every card, and editing it invalidates the store"
    (fresh-project!)
    (parameterize ([current-directory proj])
      (write-file! (build-path "macro.rkt")
                   "#lang racket/base"
                   "(provide hi)"
                   "(define (hi x) (format \"hello-~a\" x))")
      ; a distinct filename from "site.rkt": dynamic-require caches by resolved
      ; path, so re-requiring the same "site.rkt" fresh-project! already loaded
      ; would silently return its stale (no-extension-module) config.
      (write-file! (build-path "site-em.rkt")
                   "#lang racket/base"
                   "(provide site)"
                   (string-append "(define site (hash 'domain \"example.com\" 'title \"T\" 'description \"D\""
                                  " 'output-path \"_build\" 'extension-module \"macro.rkt\"))"))
      (setup-config! "site-em.rkt")
      (write-file! (build-path "content" "post" "em.scrbl")
                   "@title{EM}" "@date{2024-01-01}" "@p{@hi{world}}"))
    (check-true (rebuilt? (build!) "em"))
    (check-true (regexp-match? #rx"hello-world" (output-index "_build" "em"))
                "the extension-module's binding is callable from the card with no per-card require")

    (sleep 1) ; dynamic-rerequire's mtime check has 1s resolution; see the revert test above
    (parameterize ([current-directory proj])
      (write-file! (build-path "macro.rkt")
                   "#lang racket/base"
                   "(provide hi)"
                   "(define (hi x) (format \"goodbye-~a\" x))"))
    (check-true (rebuilt? (build!) "em")
                "editing the extension-module (scrbl untouched) must invalidate the store")
    (check-true (regexp-match? #rx"goodbye-world" (output-index "_build" "em"))
                "the rebuild picks up the extension-module's new definition")))
