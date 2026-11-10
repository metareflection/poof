#lang at-exp racket
;; -*- Scheme -*-

(require
  (only-in scribble/base
    bold nested elem subsubsection
    seclink verbatim linebreak image subscript hyperlink)
  scriblib/bibtex
  (only-in scribble/core make-style current-link-render-style link-render-style)
  (only-in scribble/manual racket racketblock code codeblock litchar itemize item)
  (only-in scriblib/autobib make-bib authors define-cite)
  (only-in scribble-abbrevs appendix)
  (only-in scribble/html-properties css-addition head-extra html-defaults)
  (only-in scribble/latex-properties tex-addition make-tex-addition latex-defaults)
  (only-in scribble-math/dollar $)

  scribble/html-properties
  scriblib/render-cond
;; scribble/minted
  syntax/parse/define
  "enumitem.rkt"
  "util.rkt"
  "bibtex-unused.rkt"
  (for-syntax "util.rkt")
  (for-label racket))

(provide
  (all-defined-out)
  (all-from-out scriblib/bibtex)
;; (all-from-out scribble/core)
  (all-from-out scribble/manual)
;; (all-from-out scribble/example)
;; (all-from-out scribble/footnote)
  (all-from-out scriblib/bibtex)
  (all-from-out scriblib/autobib)
  (all-from-out scribble-abbrevs)
  (all-from-out scribble-math/dollar)
  (all-from-out syntax/parse/define)
;;  (all-from-out "examples-module.rkt")
  (all-from-out "enumitem.rkt")
  (all-from-out "util.rkt")
  (for-syntax (all-from-out "util.rkt")))

(define ltuo-version
  (substring (git-version "ltuo-*") 5))

(define ltuo-url
  "https://fare.tunes.org/files/cs/poof/ltuo.html")

(define ltuo-date (git-revision-date))


(define-simple-macro (r a ...) (racket a ...))
(define (omega) "ω")
(define-simple-macro (c a ...) (elem #:style 'tt a ...))
(define-simple-macro (Code a ...) (list (verbatim a ...) (tex "\\addvspace{0.5\\baselineskip}\n")))
(define-simple-macro (Definitions a ...) (examples/module poof #:no-result a ...))
(define-simple-macro (Examples a ...) (examples #:eval poof #:no-result a ...))
(define-simple-macro (Checks a ...) (examples #:eval poof #:label #f a ...))
(define-simple-macro (λ formals body ...) (lambda formals body ...))
(define-simple-macro (TODO body ...) '())
(define-simple-macro (Xitemize body ...) (list body ...))
(define-simple-macro (Xitem body ...) (list " " body ... " "))
(define (Fsub) (list (html-elem (list "F" (subscript "≤")))
                     (tex-elem (tex "$F_{\\leq}$"))))

(define super 'super)
(define self 'self)

(define-values (~cite citet generate-bibliography unused-bibtex-keys report-unused-bibtex)
  (setup-bibtex "ltuo.bib"))
(define (~nocite . x) (let ((_ (apply ~cite x))) (void)))

(define-simple-macro (defsection name tag text) (define (name (x text)) (seclink tag x)))

(define (html-extras-properties)
  (when/list (render-html?)
    (list (head-extra
            '(link ([rel "icon"]
                    [href "resources/pic/cube.svg"]
                    [type "image/svg+xml"])))))) ;; or image/x-icon, image/png

(define (latex-extras-properties)
  (list (tex-addition
          @at-exp->bytes/utf-8{
\usepackage[paperwidth=6in, paperheight=9in,
            inner=0.80in, outer=0.55in, top=0.65in, bottom=0.75in]{geometry}
\usepackage{xurl}
\AtBeginDocument{%
  \AutobibNeedlines=4\relax
  \renewcommand{\AutobibEntrySetup}{%
    \emergencystretch=2em
    \tolerance=1000}}
\AddToHookNext{env/titlepage/end}{%
  \par\noindent
  {\centering\includegraphics[width=0.75\textwidth]{@(cube-path)}\\[3em]
  \makebox[\linewidth]{\small\url{@|ltuo-url|}}}
  \par}

%% lualatex stuff
\errorcontextlines=100
\usepackage{newunicodechar}
\providecommand{\DeclareUnicodeCharacter}[2]{%
  \begingroup
  \lccode`\~="#1\relax % "
  \lowercase{\endgroup\newunicodechar{~}}{#2}%
}

\DeclareUnicodeCharacter{3BB}{\ensuremath{\lambda}} % λ
\DeclareUnicodeCharacter{1D62}{\ensuremath{{}_{i}}} % ᵢ
\DeclareUnicodeCharacter{2026}{\ifmmode\ldots\else\textellipsis\fi} % …
\DeclareUnicodeCharacter{2077}{\ensuremath{{}^7{}}} % ⁷
\DeclareUnicodeCharacter{207F}{\ensuremath{{}^{n}}} % ⁿ
\DeclareUnicodeCharacter{2096}{\ensuremath{{}_{k}}} % ₖ
\DeclareUnicodeCharacter{21DD}{\ensuremath{\rightsquigarrow}} % ⇝
\DeclareUnicodeCharacter{225C}{\ensuremath{\triangleq}} % ≜
\DeclareUnicodeCharacter{2264}{\ensuremath{\leq}} % ≤
\DeclareUnicodeCharacter{22C2}{\ensuremath{\bigcap}} % ⋂
\DeclareUnicodeCharacter{1D52D}{\ensuremath{\mathfrak{p}}} % 𝔭
\hypersetup{
  pdftitle={Lambda: the Ultimate Object},
  pdfauthor={François-René Rideau},
  pdfsubject={Object Orientation Elucidated},
  pdfkeywords={object orientation, object-oriented programming, functional programming,
               programming languages, inheritance, modularity, extensibility, C4},
  pdfinfo={
    LtUOVersion={@|ltuo-version|},
    CanonicalURL={@|ltuo-url|}
  },
  colorlinks=false,
  linkbordercolor=red,   % Internal links: red
  urlbordercolor=blue,   % External URLs: blue
  citebordercolor=green  % Citation links: green
}
})))

(define (ltuo-style)
  (make-style "ltuo" ; name is arbitrary, just needs to be non-false
    (append (html-extras-properties)
            (latex-extras-properties))))

(define (cube-path)
  (path->string (build-path (current-directory) "resources/pic/cube.pdf")))

(define (cube-logo)
  (cond
    ((render-html?)
     (image "resources/pic/cube.svg"
       #:scale 1.6
       #:style (make-style "centered-inline"
                 (list
                   (css-addition #".centered-inline { display: block; text-align: center; margin: 0.5em auto; max-width: 100%; }")))
       (elem "Cube logo")))
    ((render-latex?)
      (exact-chars (string-append "\\includegraphics[width=0.75\\textwidth]{" (cube-path) "}")))
    (else '())))

;; scribble/report subsubsub*section does not work https://github.com/racket/scribble/issues/540
#;
(define (Paragraph . x)
  (list (html-elem (elem (bold x) "  "))
        (tex-elem (elem (tex "\\paragraph{") x (tex "}")))))
(define Paragraph subsubsection)

(current-link-render-style (link-render-style 'number-and-title))

(define (pommette)
  (hyperlink "https://github.com/metareflection/poof/blob/main/pommette/pommette.scm" "pommette"))
