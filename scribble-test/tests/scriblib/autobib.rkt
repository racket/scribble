#lang racket/base

(require rackunit racket/list scriblib/autobib scribble/base scribble/core)

(error-print-width 2000)

(test-case "define-cite"
  ;; Check that `define-cite` binds the expected identifiers

  (let ()
    (define-cite cite citet gen-bib)
    (check-pred values (void cite citet gen-bib)))

  (let ()
    (define-cite cite citet gen-bib
      #:cite-author cite-author
      #:cite-year cite-year)
    (check-pred values (void cite citet gen-bib cite-author cite-year))))

(test-case "proceedings-location"
  (check-not-exn
    (λ () (proceedings-location "RacketCon" #:pages '(1 2) #:series 3 #:volume 4)))
  (check-not-exn
    (λ () (proceedings-location 'PLDI)))
  (check-exn exn:fail:contract?
    (λ () (proceedings-location "USENIX" #:pages "4--5"))))

(test-case "journal-location"
  (check-not-exn
    (λ () (journal-location "CACM" #:pages '(1 2) #:number 3 #:volume 4)))
  (check-not-exn
    (λ () (journal-location 'JFP)))
  (check-exn exn:fail:contract?
    (λ () (journal-location "Journal of Chromatography" #:pages 30)))
  ;; title is a genuinely required argument: passing #f (i.e. no real
  ;; information) raises via ensure-nontrivial-content instead of quietly
  ;; producing #f.
  (check-exn exn:fail:contract?
    (λ () (journal-location #f))))

(test-case "book-location"
  (check-not-exn
    (λ () (book-location #:edition 1 #:publisher "A.C. Clayton")))
  (check-not-exn
    (λ () (book-location #:edition 'B #:publisher 'Elsiver)))
  (check-not-exn
    (λ () (book-location))))

(test-case "webpage-location"
  (check-not-exn
    (λ () (webpage-location "https://www.racket-lang.org")))
  (check-not-exn
    (λ () (webpage-location "https://www.racket-lang.org" #:accessed "January 2024")))
  (check-not-exn
    (λ () (webpage-location))))

(define (mk-bookloc-elem/ed ed)
  (elem ed " edition"))

(test-case "book-location-edition-capitalization"
  (check-equal? (book-location #:edition 'a)
                (mk-bookloc-elem/ed "A"))
  (check-equal? (book-location #:edition "first")
                (mk-bookloc-elem/ed "First"))
  (check-equal? (book-location #:edition 'Third)
                (mk-bookloc-elem/ed "Third"))
  (check-equal? (book-location #:edition 1)
                (mk-bookloc-elem/ed "1"))
  (check-equal? (book-location #:edition "1st")
                (mk-bookloc-elem/ed "1st"))
  (check-equal? (book-location #:edition "4th")
                (mk-bookloc-elem/ed "4th")))

(test-case "techrpt-location"
  (check-not-exn
    (λ () (techrpt-location #:institution "MIT" #:number 'AIM-353)))
  (check-not-exn
    (λ () (techrpt-location #:institution 'UCB)))
  ;; institution is a genuinely required argument, so techrpt-location is
  ;; contracted to always return an element: passing #f violates that
  ;; contract instead of quietly producing #f.
  (check-exn exn:fail:contract?
    (λ () (techrpt-location #:institution #f))))

(test-case "book-chapter-location"
  (check-not-exn
    (λ () (book-chapter-location "Handbook of X" #:publisher "Springer")))
  ;; title (the leading location argument) is a genuinely required argument,
  ;; so book-chapter-location is contracted to always return an element:
  ;; passing #f violates that contract instead of quietly producing #f.
  (check-exn exn:fail:contract?
    (λ () (book-chapter-location #f))))

(test-case "dissertation-location"
  (check-not-exn
    (λ () (dissertation-location #:institution "New College")))
  (check-not-exn
    (λ () (dissertation-location #:institution 'Oberlin)))
  (check-not-exn
    (λ () (dissertation-location #:institution "Georgetown University" #:degree "BS")))
  (check-exn exn:fail:contract?
    (λ () (dissertation-location #:degree "PhD"))))

(test-case "authors"
  ;; Define authors, make a bibliography
  ;; https://github.com/racket/scribble/issues/216

  (check-not-exn
    (lambda ()
      (define-cite cite citet gen-bib)
      (define x*
        (map
          cite
          (list
            (make-bib
              #:title "Histoire d'une Montagne"
              #:author (authors "Elisée Reclus"))
            (make-bib
              #:title "The Jeffersonians"
              #:author (authors "Richard B. Morris" "James Leslie Woods"))
            (make-bib
              #:title "Lucifer Magazine"
              #:author (authors "H.P. Blavatsky" (other-authors)))
            (make-bib
              #:title "Dean's Electronics"
              #:author (authors (org-author-name "robco") (org-author-name (authors "industries"))
                                (editor "mister") (editor (authors "crowley"))
                                (other-authors))))))
      (gen-bib))))

(test-case "number-style bibliography is single-column"
  (let ()
    (define-cite cite citet gen-bib #:style number-style)

    (define b
      (make-bib #:author "Alice Alpha"
                #:title "First Paper"
                #:date "2020"))

    ;; Make the entry reachable by the bibliography generator.
    (cite b)

    (define bib (gen-bib #:sec-title #f))

    (check-pred table? bib)

    ;; Every bibliography row should now contain exactly one cell.
    (for ([row (in-list (table-blockss bib))])
      (check-equal? (length row) 1))))

(test-case "default doi-rendering uses the breakable url style"
  ;; LaTeX can only break a DOI across lines when it is rendered
  ;; with the 'url style (\Snolinkurl), like url-rendering does.
  (define (url-styled-strings c)
    (cond [(element? c)
           (append (if (eq? (element-style c) 'url)
                       (list (content->string (element-content c)))
                       '())
                   (url-styled-strings (element-content c)))]
          [(list? c) (append-map url-styled-strings c)]
          [else '()]))
  (check-equal? (url-styled-strings ((doi-rendering) "10.1145/3158140"))
                '("10.1145/3158140")))
