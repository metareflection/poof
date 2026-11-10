#lang at-exp racket
;; -*- Scheme -*-

(provide (all-defined-out))

(require (only-in scribble/base ~ emph elem linebreak nested italic smaller bold para
                  section subsection include-section)
         (only-in scribble/core paragraph make-paragraph make-compound-paragraph
                                make-style plain content->string)
         (only-in scribble/decode decode-flow)
         (only-in scriblib/footnote note define-footnote)
         (only-in scriblib/render-cond cond-element cond-block)
         (only-in scribble/html-properties css-addition html-defaults)
         (only-in scribble/latex-properties tex-addition make-tex-addition latex-defaults)
         (only-in scribble/text output))

(require scribble/html-properties)
#;
(define-syntax-rule (when-not condition body ...)
  (when (not condition) body ...))

(define render-mode
  (make-parameter (string->symbol (or (getenv "RENDER_MODE") "html"))))

(define (render-html?) (eq? (render-mode) 'html))
(define (render-latex?) (eq? (render-mode) 'latex))
(define (render-text?) (eq? (render-mode) 'text))

(define-syntax-rule (when/list condition body ...)
  (if condition (begin body ...) '()))

(define-syntax-rule (tex-block content)
  (cond-block (latex content) (else (nested))))
(define-syntax-rule (tex-elem content)
  (cond-element (latex content) (else '())))

(define-syntax-rule (html-block content)
  (cond-block (html content) (else (nested))))
(define-syntax-rule (html-elem content)
  (cond-element (html content) (else '())))

(define (exact-chars . args) (apply elem #:style (make-style #f '(exact-chars)) args))
(define (pretitle content) (make-paragraph (make-style 'pretitle '()) content))
(define (tex . args) (tex-elem (apply exact-chars args)))
(define (noindent) (tex "\\noindent"))

(define (at-exp->string . pieces)
  (define out (open-output-string))
  (output pieces out)
  (get-output-string out))

(define (at-exp->bytes/utf-8 . pieces)
  (string->bytes/utf-8 (apply at-exp->string pieces)))

;; TODO: find how to insert raw html
;;(define (Html . args) (html-only (apply elem #:style (make-style #f '(exact-chars)) args)))
(define (hhr) (html-elem (elem #:style (make-style #f (list (make-alt-tag "hr"))))))

(define-footnote my-note #:margin)
(define (footnote-style)
  (and (render-html?)
    (make-style "footnote-style"
      (list (make-css-addition
             #"
.FootnoteTargetNumber {
  vertical-align: baseline; /* cancel superscript */
  font-size: 1em; /* cancel superscript scale */
}
.FootnoteTargetNumber:after {
  content: \": \"
}
")))))

(define (xnote x . y)
  (list (elem #:style (footnote-style) x)
        (my-note
           (list y (html-elem (list (linebreak) (linebreak) (linebreak)))))))

(define (Note . x)
  (apply xnote "" x))

(define epigraph-style
  (make-style
   #f
   (list (make-tex-addition
          @at-exp->bytes/utf-8{
\usepackage{epigraph}
\setlength\epigraphwidth{.70\textwidth}})
         (make-css-addition
          @at-exp->bytes/utf-8{
.epigraph {
  width: 70%; max-width: 70%;
  font-size: 0.95em;
  margin-left: 30%; }
.epigraph-attribution {
  margin-top: 1em; font-style: normal;
  font-size: 0.90em; color: #555; }}))))

(define (epigraph-attribution attribution)
  (if attribution
    (elem #:style "epigraph-attribution"
          (smaller (list "— " attribution)))
    '()))

(define (epigraph #:attribution (attribution #f) #:- (- #f) . text)
  (nested
   #:style epigraph-style
   (tex-block
    (nested
     (exact-chars "\\epigraph{")
     text
     (exact-chars "}{")
     (or attribution - '())
     (exact-chars "}")
     (noindent)))
   (html-block
    (nested
     (nested
      #:style "epigraph"
      text
      (epigraph-attribution (or attribution -)))))))

(define book-abstract-style
  (make-style
   #f
   (list (make-css-addition
          @at-exp->bytes/utf-8{
.book-abstract {
  margin: 2em auto 2em 2em; max-width: 90%;
  font-size: 0.92em;
  line-height: 1.2; }})
         (make-tex-addition
          #"\\usepackage{changepage}"))))

(define (book-abstract . text)
  (nested
   #:style book-abstract-style
   (tex-block
    (nested
     (exact-chars
      "\n\\begin{adjustwidth}{0.05\\textwidth}{0.05\\textwidth}")
     text
     (exact-chars "\\end{adjustwidth}")))
   (html-block
    (nested
     (nested
      #:style "book-abstract"
      text)))))


(define chapter-number (make-parameter 1))
(define (set-chapter-number n)
  (chapter-number n)
  (exercise-number 1))
(define exercise-number (make-parameter 1))
(define tagged-exercises (make-hash))
(define (exercise-ref tag) ;; TODO: make it clickable
  (hash-ref tagged-exercises tag #f))

;; Easy Medium Difficult Research
(define (exercise #:difficulty (difficulty #f) #:tag (tag #f) . text)
  (define chapter (chapter-number))
  (define number (exercise-number))
  (define id (format "~a.~a" chapter number))
  (when tag (hash-set! tagged-exercises tag id))
  (exercise-number (add1 number))
  (define heading
    (list
     (tex "~\\\\{}\\noindent")
     (bold
      (elem "Exercise " id
            (if difficulty
                (elem " (" difficulty ")")
                "")))
     " "))
  (define blocks (decode-flow text))
  (match blocks
    [(cons (paragraph style content) rest)
     (make-compound-paragraph
      plain
      (cons (make-paragraph style (append heading content))
            rest))]
    ['()
     (make-paragraph plain heading)]
    [_
     (make-compound-paragraph
      plain
      (cons (make-paragraph plain heading)
            blocks))]))

(define (linebreak* [tex-spacing #f])
  (if (and (render-latex?) tex-spacing)
      (tex "\\\\[" tex-spacing "]")
      (linebreak)))
(define (tex-linebreak)
  (when/list (render-latex?) (linebreak)))
(define ~~
  (when/list (render-latex?) (list ~ ~)))

(define (anonymize x . y) y)
(define (GerbilScheme) (anonymize "our Scheme implementation" "Gerbil Scheme"))
(define (principle . x) (bold (emph x)))
(define (Quote . x) (apply nested #:style "quote" x))

(define XXXX-counter 1)

(define (XXXX . x)
  (let ((n XXXX-counter))
    (set! XXXX-counter (+ XXXX-counter 1))
    (list
     (subsection #:style 'unnumbered
                 #:tag (format "XXXX ~a" n)
                 (format "XXX EDIT HERE ~aXXX" (if (> n 1) (format "~a " n) "")))
     (tex "\\noindent")
     (bold "XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX"))))

(define dedication-style
  (make-style
   "Dedication"
   (list
    (css-addition
     #".Dedication {
         box-sizing: border-box;
         width: min(30em, calc(100% - 3rem));
         margin: 0 auto;
         font-size: 0.9em;
         font-style: italic;
         line-height: 1.6;
         text-align: left;
       }

       .Dedication p {
         text-indent: 0;
       }"))))

(define (dedication . x)
  (cond
   ((render-html?)
    (nested #:style dedication-style (para x)))
   ((render-latex?)
    (list
     (tex "\\cleardoublepage\\thispagestyle{empty}\\vspace*{\\fill}
           \\begin{center}\\begin{minipage}{0.72\\textwidth}\\itshape{}")
     x
     (tex "\\end{minipage}\\end{center}\\vspace*{\\fill}\\cleardoublepage{}")))))

(require racket/date
         racket/port
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path book-dir ".")

(define (git-version [match #f] [dir book-dir])
   (define git (find-executable-path "git"))
   (if git
       (let ([ok? #f])
         (define output
           (with-output-to-string
             (lambda ()
               (set! ok?
                 (parameterize ([current-directory book-dir])
                   (apply system* git
                          "describe"
                          "--tags" "--always" "--dirty"
                          (if match (list "--match" match) '())))))))
         (if ok? (string-trim output) "unversioned"))
       "unversioned"))

(define (git-revision-date [dir book-dir])
  (define git (find-executable-path "git"))

  (define (git-output . args)
    (define out (open-output-bytes))
    (and git
         (parameterize ([current-input-port (open-input-bytes #"")]
                        [current-output-port out]
                        [current-error-port (open-output-nowhere)])
           (apply system* git "--no-optional-locks" "-C" dir args))
         (get-output-bytes out)))

  (define (dirty-mtime status)
    (define root-output (git-output "rev-parse" "--show-toplevel"))
    (and root-output
         ;; Strip the terminating newline, preserving whitespace in the path.
         (let ([root (bytes->path
                      (subbytes root-output 0 (sub1 (bytes-length root-output))))])
           (for/fold ([latest #f])
                     ([entry (in-list (regexp-split #rx#"\0" status))]
                      #:when (positive? (bytes-length entry)))
             ;; Each entry is two status bytes, a space, then the path.
             (define path (build-path root (bytes->path (subbytes entry 3))))
             (define mtime
               (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
                 (hash-ref (file-or-directory-stat path #t) 'modify-time-seconds)))
             (cond
               [(not mtime) latest]
               [latest (max latest mtime)]
               [else mtime])))))

  (define status
    (git-output "status" "--porcelain=v1" "-z"
                "--no-renames" "--untracked-files=all"))
  (define timestamp
    (cond
      [(not status) #f]
      [(positive? (bytes-length status)) (dirty-mtime status)]
      [else
       (define commit
         (git-output "log" "-1" "--no-show-signature" "--no-notes"
                     "--format=%ct" "HEAD" "--"))
       (and commit (string->number (string-trim (bytes->string/utf-8 commit))))]))
  (parameterize ([date-display-format 'iso-8601])
    (date->string (seconds->date (or timestamp (current-seconds)) #f))))
