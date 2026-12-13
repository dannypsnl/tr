#lang racket
(require racket/set
         rackcheck
         "../private/build.rkt"
         "../private/config.rkt")

;; dynamic-rerequire caches a module by resolved path for the process's
;; lifetime and only reloads on a newer mtime (1s resolution); a
;; property-based run does many trials in one process, so reusing one fixed
;; proj dir + fixed card ids across trials risks a later trial's build
;; silently reading an earlier trial's cached module. Each trial gets its own
;; proj dir instead -- see tests/test-build-cache.rkt's similar note about
;; not reusing an addr a prior test-case already loaded.
(define trial-count (box 0))
(define proj #f)

(define (write-file! path . lines)
  (define dir (path-only path))
  (when dir (make-directory* dir))
  (call-with-output-file path #:exists 'replace
    (lambda (out) (for ([l lines]) (displayln l out)))))

(define (fresh-project!)
  (set-box! trial-count (add1 (unbox trial-count)))
  (set! proj (build-path "/tmp" (format "tr-test-build-cache-pbt-~a" (unbox trial-count))))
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

;; bump a file's mtime into the future instead of (sleep 1); dynamic-rerequire
;; only reloads a module when its source's mtime has advanced past what it
;; last saw, at 1s resolution -- see tests/test-build-cache.rkt's comments.
(define (touch-forward! path)
  (file-or-directory-modify-seconds
    path (+ 1 (file-or-directory-modify-seconds path))))


(define words '("alpha" "beta" "gamma" "delta" "epsilon"))

(struct card (id title mentions transcludes locals nested body) #:transparent)

(define (mk id title
            #:mentions [mentions '()] #:transcludes [transcludes '()]
            #:locals [locals '()] #:nested [nested '()] #:body [body '()])
  (card id title mentions transcludes locals nested body))

(define (all-transcludes c)
  (append (card-transcludes c) (card-locals c) (card-nested c)))

(define (gen:edges earlier-ids)
  (gen:let ([roles (apply gen:tuple
                          (for/list ([_ earlier-ids])
                            (gen:one-of '(none mention transclude local nested))))])
           (for/fold ([h (hash)]) ([x earlier-ids] [r roles])
             (hash-update h r (lambda (l) (cons x l)) '()))))

(define (gen:card i earlier-ids)
  (gen:let ([title (gen:one-of words)]
            [edges (gen:edges earlier-ids)]
            [body (gen:list (gen:one-of words) #:max-length 3)])
           (define (role r) (hash-ref edges r '()))
           (card (format "c~a" i) title
                 (role 'mention) (role 'transclude) (role 'local) (role 'nested) body)))

(define (gen:card-graph #:max-cards [max-cards 5])
  (gen:bind
    (gen:integer-in 1 max-cards)
    (lambda (n)
      (apply gen:tuple
             (for/list ([i n])
               (gen:card i (for/list ([j i]) (format "c~a" j))))))))

(define (card->scrbl-lines c)
  (define (refs form addrs) (for/list ([a addrs]) (format "@~a{~a}" form a)))
  (define (wrap template addrs)
    (if (null? addrs) '() (list (format template (string-join (refs "transclude" addrs) " ")))))
  (define body-words (if (null? (card-body c)) '("x") (card-body c)))
  (list (format "@title{~a}" (card-title c))
        "@date{2024-01-01}"
        (string-join (append (list (format "@p{~a}" (string-join body-words " ")))
                             (refs "mention" (card-mentions c))
                             (refs "transclude" (card-transcludes c))
                             (wrap "@tr/card{@title{L} ~a}" (card-locals c))
                             (wrap "@tr/card{@title{O} @tr/card{@title{I} ~a}}" (card-nested c)))
                     " ")))

(define (write-graph! graph)
  (for ([c graph])
    (apply write-file!
           (build-path proj "content" "post" (format "~a.scrbl" (card-id c)))
           (card->scrbl-lines c))))

(define (apply-edit c edit-kind marker)
  (case edit-kind
    [(title) (struct-copy card c [title (string-append (card-title c) "-" marker)])]
    [(body) (struct-copy card c [body (cons marker (card-body c))])]))

(define (referrers-via graph edge-of)
  (define h (make-hash))
  (for* ([c graph] [dep (edge-of c)])
    (hash-update! h dep (lambda (l) (cons (card-id c) l)) '()))
  h)

(define (closure-from h seed-ids)
  (let loop ([frontier seed-ids] [seen (list->set seed-ids)])
    (define next (for*/list ([id frontier] [r (hash-ref h id '())] #:unless (set-member? seen r)) r))
    (if (null? next) seen (loop next (set-union seen (list->set next))))))

(define (neighbor-title-deps-of graph)
  (define h (make-hash))
  (define (add! a b) (hash-update! h a (lambda (l) (cons b l)) '()))
  (for* ([c graph] [m (append (card-mentions c) (all-transcludes c))])
    (add! (card-id c) m)
    (add! m (card-id c)))
  h)

(define (expected-rebuild graph edited-id edit-kind)
  (define neighbor-title-deps (neighbor-title-deps-of graph))
  (define transclude-referrers (referrers-via graph all-transcludes))
  (define seed (cons edited-id (if (eq? edit-kind 'title) (hash-ref neighbor-title-deps edited-id '()) '())))
  (closure-from transclude-referrers seed))

(define (single-edit-holds? graph edit-index edit-kind marker)
  (fresh-project!)
  (write-graph! graph)
  (build!)

  (define edited-card (list-ref graph edit-index))
  (define edited-id (card-id edited-card))
  (define edited-path (build-path proj "content" "post" (format "~a.scrbl" edited-id)))
  (define graph* (list-set graph edit-index (apply-edit edited-card edit-kind marker)))

  (write-graph! (list (list-ref graph* edit-index)))
  (touch-forward! edited-path)

  (equal? (build!) (expected-rebuild graph edited-id edit-kind)))

(define prop:single-edit-invalidation
  (property single-edit-invalidation
            ([graph (gen:card-graph #:max-cards 5)]
             [edit-index (gen:integer-in 0 (sub1 (length graph)))]
             [edit-kind (gen:one-of '(title body))]
             [marker (gen:one-of words)])
            (single-edit-holds? graph edit-index edit-kind marker)))

(module+ test
  (require rackunit)

  (test-case "mention is bidirectional on title edit, not on body edit"
    (define graph (list (mk "c0" "Zero" #:body '("alpha"))
                        (mk "c1" "One" #:mentions '("c0") #:body '("beta"))))
    (check-true (single-edit-holds? graph 0 'title "x")
                "c1 mentions c0: c0's title changed, c1 must be in the rebuild set")
    (check-true (single-edit-holds? graph 0 'body "y")
                "c1 mentions c0: c0's body-only change must NOT drag c1 in")
    (check-true (single-edit-holds? graph 1 'title "x")
                "c1's own title changed: c0 must also rebuild via c0's backlinks")
    (check-true (single-edit-holds? graph 1 'body "y")
                "c1's body-only change must NOT drag c0 in (backlinks fold title only)"))

  (test-case "transclude referrer rebuilds on any edit, and it chains"
    (define graph (list (mk "c0" "Zero" #:body '("alpha"))
                        (mk "c1" "One" #:transcludes '("c0") #:body '("beta"))
                        (mk "c2" "Two" #:transcludes '("c1") #:body '("gamma"))))
    (check-true (single-edit-holds? graph 0 'body "y")
                "c1 transcludes c0 and c2 transcludes c1: a body-only edit to c0 must rebuild all three"))

  (test-case "transclude is also bidirectional on title edit (via context, not just backlinks)"
    (define graph (list (mk "c0" "delta")
                        (mk "c1" "beta")
                        (mk "c2" "gamma" #:transcludes '("c1"))
                        (mk "c3" "delta" #:mentions '("c1") #:transcludes '("c0"))))
    (check-true (single-edit-holds? graph 2 'title "epsilon")
                "c2 transcludes c1: c2's title changed, c1 must also rebuild via c1's context"))

  (test-case "transclude inside @tr/card, nested or not, behaves like a top-level transclude"
    (define graph (list (mk "c0" "Zero" #:body '("alpha"))
                        (mk "c1" "One" #:locals '("c0"))
                        (mk "c2" "Two" #:nested '("c1"))))
    (check-true (single-edit-holds? graph 0 'body "y"))
    (check-true (single-edit-holds? graph 2 'title "x")))

  (define num-trials
    (or (let ([v (getenv "TR_PBT_TESTS")]) (and v (string->number v)))
        40))
  ;; make-config's own default deadline is a fixed 60s regardless of #:tests,
  ;; so a large TR_PBT_TESTS run would silently truncate ("timed out") well
  ;; before finishing; scale it with num-trials instead (generous per-trial
  ;; ceiling -- this only bounds worst case, it doesn't slow a normal run).
  (check-property (make-config #:tests num-trials
                               #:deadline (+ (current-inexact-milliseconds) (* num-trials 5000)))
                  prop:single-edit-invalidation))
