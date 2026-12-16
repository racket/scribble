#lang scribble/manual
@(require (for-label (only-in scribble/core content?)
                     scribble/struct
                     scriblib/autobib
                     racket/base
                     racket/contract))

@title[#:tag "autobib"]{Bibliographies}

@defmodule[scriblib/autobib]

This library provides support for bibliography management in a Scribble
document. The @racket[define-cite] form is used to bind procedures
that create in-line citations and generate the bibliography in the
document.

Individual bibliography entries are created with the @racket[make-bib]
function. See below for an example.

@codeblock|{
  #lang scribble/base

  @(require scriblib/autobib)

  @(define-cite ~cite citet generate-bibliography)

  @(define plt-tr1
     (make-bib
      #:title    "Reference: Racket"
      #:author   (authors "Matthew Flatt" "PLT")
      #:date     "2010"
      #:location (techrpt-location #:institution "PLT Inc."
                                   #:number "PLT-TR-2010-1")
      #:url      "http://racket-lang.org/tr1/"))

  Racket is fun@~cite[plt-tr1].

  @(generate-bibliography)
}|

For citations that reference a page number or section, the @racket[in-bib]
function can be used. For example, the following snippet:

@codeblock[#:keep-lang-line? #f]|{
  #lang scribble/base
  Racket has a contract library.@~cite[(in-bib plt-tr1 ", §8")]
}|

includes a citation to section 8 of the Racket reference.

@history[#:changed "1.61"
  @elem{Added fields and location types for better bibtex support.}
         #:changed "1.68"
  @elem{Improved bibliography layout, added support for
        multi-paragraph notes and extended support for
        structured content in bibliography fields.}]


@defform/subs[(define-cite ~cite-id citet-id generate-bibliography-id
                           option ...)
              ([option (code:line #:style style-expr)
                       (code:line #:disambiguate disambiguator-expr)
                       (code:line #:spaces spaces-expr)
                       (code:line #:render-date-in-bib render-date-expr)
                       (code:line #:render-date-in-cite render-date-expr)
                       (code:line #:date<? date-compare-expr)
                       (code:line #:date=? date-compare-expr)
                       (code:line #:cite-author cite-author-id)
                       (code:line #:cite-year cite-year-id)])
              #:contracts ([style-expr (or/c number-style author+date-style author+date-square-bracket-style)]
                           [spaces-expr number?]
                           [disambiguator-expr (or/c #f (-> exact-nonnegative-integer? element?))]
                           [render-date-expr (or/c #f (-> date? element?))]
                           [date-compare-expr (or/c #f (-> date? date? boolean?))])]{

Binds @racket[~cite-id], @racket[citet-id],
@racket[generate-bibliography-id], (optionally)
@racket[cite-author-id], and (optionally) @racket[cite-year-id] which
share state to accumulate and render citations.

The function bound to @racket[~cite-id] produces a citation referring
to one or more bibliography entries with a preceding non-breaking
space, by default sorting the entries to match the bibliography order.
It has the contract

@racketblock[
(->* (bib?) (#:sort? any/c) #:rest (listof bib?) element?)
]

The function bound to @racket[citet-id] generates an element suitable
for use as a noun---referring to a document or its author---for one
or more bibliography entries which have the same authors. It has the contract

@racketblock[
(->* (bib?) () #:rest (listof bib?) element?)
]

The function bound to @racket[generate-bibliography-id] generates the
section for the bibliography, with a title as per the @racket[#:sec-title] argument
(defaults to @racket["Bibliography"]) and a tag as per the @racket[#:tag] argument
(defaults to @racket["doc-bibliography"]).
If the @racket[#:sec-title] argument is @racket[#f] instead a string,
only the content of the bibliography is created, as a table,
and not the enclosing section as a part.

@racketblock[
(->* () (#:tag string? #:sec-title (or/c #f string?))
     (or/c part? block?))
]

If provided, the function bound to @racket[cite-author-id]
generates an element containing the authors of a paper.

@racketblock[
 (->* (bib?) element?)
]

If provided, the function bound to @racket[cite-year-id]
generates an element containing the year the paper was
published in, or possibly multiple years if multiple papers
are provided.

@racketblock[
 (->* (bib?) #:rest (listof? bib?) element?)
]

The functions bound to @racket[cite-author-id] and
@racket[cite-year-id] make it possible to create possessive textual citations.

@codeblock[#:keep-lang-line? #f]|{
 #lang scribble/base
 @citeauthor[scribble-cite]'s (@citeyear[scribble-cite]) autobib
 library is pretty nifty.
}|

The optional @racket[spaces-expr] determines the number of blank lines that appear
between citations. The default number of lines is 1.

The optional @racket[style-expr] determines the way that citations and
the bibliography are rendered.@margin-note*{Programmer-defined styles
may be supported in the future.} Currently, two built-in styles are
provided, and @racket[author+date-style] is the default.

For @racket[author+date-style],
if two citations' references would render the same (as judged by equal
authors and dates that are considered the same) but are different, the
optionally provided function from @racket[disambiguator-expr] is used
to add an extra element after the date; the default disambiguator adds
@litchar{a}, @litchar{b}, @etc until @litchar{z}, and anything more
ambiguous raises an exception. Date comparison is controlled by
@racket[date-compare-expr]s. Dates in citations and dates in the
bibliography may be rendered differently, as specified by the
optionally given @racket[render-date-expr] functions.

@history[#:changed "1.22" "Add optional ids for author-name and author-year"]
}

@deftogether[(
@defthing[author+date-style any/c]
@defthing[author+date-square-bracket-style any/c]
@defthing[number-style any/c]
)]{

Styles for use with @racket[define-cite].

With @racket[number-style], bibliography entries use hanging
indentation in HTML and LaTeX output, with citation numbers
aligned in a separate label column. Text output instead
separates each number from its entry with a non-breaking space.

The @racket[author+date-square-bracket-style] definition is the same
as @racket[author+date-style], except that references to citations
are enclosed in @litchar["[]"] instead of @litchar["()"].

In LaTeX output, Scribble tries to keep short bibliography
entries together, reserving at least five lines before starting
an entry. This approximates the previous behavior, which
prevented page breaks within individual entries altogether.
Longer entries may now span pages.

The @tt{\AutobibNeedlines} counter controls the minimum number of lines,
defaulting to 5. Set it to 0 to disable this constraint.
The optional @tt{needspace} package is required
for the constraint to take effect;
this behavior is disabled if the package is unavailable,
as if the counter were 0.

The @tt{\AutobibEntrySetup} command, empty by default,
allows additional LaTeX settings to be applied locally
to each bibliography entry.

To require four lines before each entry and relax line breaking
for long annotations, configure these settings using @tt{\AtBeginDocument}
from e.g. a @racket[tex-addition] that you add to your document's style:

@racketblock[
(tex-addition
  (bytes-append
    #"\\AtBeginDocument{%\n"
    #"  \\AutobibNeedlines=4\\relax\n"
    #"  \\renewcommand{\\AutobibEntrySetup}{%\n"
    #"    \\emergencystretch=2em\n"
    #"    \\tolerance=1000}}%\n"))]}

@defproc[(bib? [v any/c]) boolean?]{

Returns @racket[#t] if @racket[v] is a value produced by
@racket[make-bib] or @racket[in-bib], @racket[#f] otherwise.}


@defproc[(make-bib [#:title title any/c]
                   [#:author author any/c #f]
                   [#:is-book? is-book? any/c #f]
                   [#:location location any/c #f]
                   [#:date date (or/c #f date? exact-nonnegative-integer? string?) #f]
                   [#:url url (or/c #f string?) #f]
                   [#:accessed accessed any/c #f]
                   [#:doi doi (or/c #f string?) #f]
                   [#:note note any/c #f])
         bib?]{

Produces a value that represents a document to cite. Except for
@racket[is-book?], @racket[url], and @racket[doi], the arguments are used as
content, except that @racket[#f] means that the information is not
supplied. Functions like @racket[proceedings-location],
@racket[author-name], and @racket[authors] help produce elements in a
standard format.

The @racket[#:note] argument may contain multiple paragraphs,
separated by blank lines. The first paragraph follows the
bibliographic information; subsequent paragraphs remain within
the same bibliography entry.

When both @racket[#:doi] and @racket[#:url] are supplied,
the DOI takes precedence.
A period is inserted after a DOI when followed by a non-empty note.
No period is appended directly to a URL.

@racket[#:accessed] gives the date a @racket[#:url] (in CSL terms, the
date it was accessed), and is only used when @racket[#:url] is displayed,
i.e. when no @racket[#:doi] is supplied. It is rendered right after the
URL, separated from it by a space, as @tt{(accessed ...)}. A period is
inserted after it when followed by a non-empty note; a naked URL (no
@racket[#:accessed]) never gets that period.

Dates are internally represented as @racket[date] values, so a @racket[date]
may be given, or a number or string that represent the year.

An element produced by a function like @racket[author-name] tracks
first, last names, and name suffixes separately, so that names can be
ordered and rendered correctly. When a string is provided as an author
name, the last non-empty sequence of alphabetic characters or
@litchar["-"] after a space is treated as the author name, and the
rest is treated as the first name.

@history[#:changed "1.49" @elem{Added @racket[#:doi].}
         #:changed "1.68"
  @elem{Added @racket[#:accessed], which replaces the accessed-date
        support provided in old form by the @racket[webpage-location]
        function. The accessed date via @racket[#:accessed] is attached directly to the
        entry instead of being embedded in its @racket[#:location],
        so it renders next to the URL rather than before the date.}]}

@defproc[(in-bib [orig bib?] [where string?]) bib?]{

Extends a bib value so that the rendered citation is suffixed with
@racket[where], which might be a page or chapter number.}

Each of the following @tt{*-location} functions combines its arguments
into a single @racket[element?]. @racket[proceedings-location],
@racket[book-location], @racket[booklet-location], @racket[misc-location],
and @racket[manual-location] may legitimately be called by
@racketmodname[scriblib/bibtex] with no useful information at all (e.g.
a BibTeX entry that supplies none of the corresponding optional fields):
each returns @racket[#f] when every one of its arguments is either
omitted (@racket[#f]) or supplied as empty content. The rest each have
at least one genuinely required argument, so they always have something
to report and never return @racket[#f].

For a handful of fields across these functions -- an edition, an editor,
a location, a page range, a series number -- @racket[#f] alone isn't
enough to tell ``omitted'' from ``supplied but empty,'' because the
field gets wrapped in surrounding text (e.g. an editor's name becomes
``NAME (Ed.)''; an edition becomes ``EDITION edition''). Omitting the
field (@racket[#f], the default) still quietly contributes nothing, but
explicitly supplying empty or otherwise trivial content for one of
these particular fields (e.g. @racket[""]) raises a contract violation
instead of silently producing an orphaned fragment like ``(Ed.)'' with
no name attached. Each function's entry below says which of its fields
this applies to.

@defproc[(proceedings-location [#:editor editor_ any/c #f]
                               [location any/c]
                               [#:series series any/c #f]
                               [#:volume volume any/c #f]
                               [#:number number any/c #f]
                               [#:pages pages (or (list/c any/c any/c) #f) #f]
                               [#:organization organization any/c #f]
                               [#:publisher publisher #f]
                               [#:address address #f])
         (or/c element? #f)]{

Combines the supplied information to produce content suitable for
describing a paper's location within a conference or workshop
proceedings. Returns @racket[#f] when every argument is omitted or
empty, except that explicitly-supplied-but-trivial content raises for
@racket[location], @racket[#:editor], @racket[#:number], and
@racket[#:pages] specifically, since each of those is wrapped in
surrounding text (see above).

@history[#:changed "1.61"
  @elem{Added fields for bibtex support: editor number organization publisher address.}
         #:changed "1.68"
  @elem{Added @racket[#f] as a possible result.}]
}

@defproc[(journal-location [title any/c]
                           [#:volume volume any/c #f]
                           [#:number number any/c #f]
                           [#:pages pages (or (list/c any/c any/c) #f) #f])
         element?]{

Combines the supplied information to produce content suitable for
describing a paper's location within a journal.
}


@defproc[(book-location [#:edition edition any/c #f]
                        [#:chapter chapter any/c #f]
                        [#:editor editor any/c #f]
                        [#:series series any/c #f]
                        [#:volume volume any/c #f]
                        [#:number number any/c #f]
                        [#:pages pages any/c #f]
                        [#:publisher publisher any/c #f]
                        [#:address address any/c #f])
         (or/c element? #f)]{
Combines the supplied information to produce content suitable for
describing a book's location. Returns @racket[#f] when every argument
is omitted or empty, except that explicitly-supplied-but-trivial
content raises for @racket[#:edition], @racket[#:editor],
@racket[#:number], and @racket[#:pages] specifically (see above).

A numeric @racket[chapter], supplied as a number or a string
of decimal digits, is prefixed with ``chapter''.
Other chapter content is used unchanged.

@history[#:changed "1.61"
  @elem{Added fields for bibtex support: editor chapter series volume number pages address.
        Made all arguments optional.}
         #:changed "1.68" @elem{Added @racket[#f] as a possible result.}]
}


@defproc[(booklet-location [#:howpublished howpublished any/c #f]
                           [#:address address any/c #f])
         (or/c element? #f)]{
Combines the supplied information to produce content suitable for
describing a booklet's location. Neither argument is wrapped in
surrounding text, so returns @racket[#f] when both are omitted or
empty, with no exceptions.

@history[#:added "1.61"
         #:changed "1.68" @elem{Added @racket[#f] as a possible result.}]
}


@defproc[(misc-location [#:howpublished howpublished any/c #f])
         (or/c element? #f)]{
Combines the supplied information to produce content suitable for
describing a bibtex misc entry's location. Its one argument isn't
wrapped in surrounding text, so returns @racket[#f] when it's omitted
or empty, with no exception.
@history[#:added "1.61"
         #:changed "1.68" @elem{Added @racket[#f] as a possible result.}]
}


@defproc[(manual-location [#:organization organization any/c #f]
                          [#:edition edition any/c #f])
         (or/c element? #f)]{
Combines the supplied information to produce content suitable for
describing a manual's location. Returns @racket[#f] when both
arguments are omitted or empty, except that explicitly-supplied-but-
trivial content raises for @racket[#:edition] specifically (see
above).

@history[#:added "1.61"
         #:changed "1.68" @elem{Added @racket[#f] as a possible result.}]
}


@defproc[(techrpt-location [#:institution institution any/c]
                           [#:type type any/c #f]
                           [#:number number any/c #f]
                           [#:address address any/c #f])
         element?]{
Combines the supplied information to produce content suitable for
describing a technical report's location.

@history[#:changed "1.61" @elem{Added fields for bibtex support: type address.}]
}

@defproc[(dissertation-location [#:institution institution any/c]
                                [#:degree degree any/c "PhD"]
                                [#:type type any/c #f]
                                [#:address address any/c #f])
         element?]{
Combines the supplied information to produce content suitable for
describing a dissertation.

@history[#:changed "1.61"
  @elem{Added fields for bibtex support: type address.}]
}


@defproc[(webpage-location [url (or/c string? #f) #f]
                           [#:accessed accessed any/c #f])
         element?]{
 Combines elements to generate an element that is suitable for
 describing a web page.

 @history[#:changed "1.61"
   @elem{Made the @racket[url] field optional.}]
}


@defproc[(book-chapter-location [title any/c]
                                [#:edition edition any/c #f]
                                [#:chapter chapter any/c #f]
                                [#:editor editor any/c #f]
                                [#:series series any/c #f]
                                [#:volume volume any/c #f]
                                [#:number number any/c #f]
                                [#:pages pages any/c #f]
                                [#:publisher publisher any/c #f]
                                [#:address address any/c #f])
         element?]{
Combines the supplied information to produce content suitable for
describing a paper's location within a chapter or part of a book or collection of books.

The @racket[chapter] argument is formatted as by @racket[book-location].

@history[#:changed "1.61"
  @elem{Added fields for bibtex support: editor chapter number address.}]
}


@defproc[(author-name [first any/c]
                      [last any/c]
                      [#:suffix suffix any/c #f])
         element?]{

Combines elements to generate an element that is suitable for
describing an author's name, especially where the last name is not
merely a sequence of ASCII alphabet letters or where the name has a
suffix (such as ``Jr.'').}

@defproc[(authors [name content?] [names content?] ...) element?]{

Combines multiple author elements into one, so that it is rendered and
alphabetized appropriately. Any of @racket[name] or @racket[names]
that are strings are
parsed in the same way as by @racket[make-bib].}

@defproc[(org-author-name [name (or/c element? string?)]) element?]{

Converts an element for an organization name to one suitable for use
as a bib-value author.}

@defproc[(other-authors) element?]{

Generates an element that is suitable for use as a ``others'' author.
When combined with another author element via @racket[authors], the
one created by @racket[other-authors] renders as ``et al.''}

@defproc[(editor [name (or/c element? string?)]) element?]{

Takes an author-name element and create one that represents the editor
of a collection. If a @racket[name] is a string, it is parsed in the
same way as by @racket[make-bib].

Raises a contract violation if @racket[name] is empty or otherwise
trivial content (e.g. @racket[""]), rather than silently producing a
name-less ``(Ed.)'' credit.

@history[#:changed "1.68"
  @elem{Raises on empty or trivial content instead of silently
        producing a bogus, name-less credit.}]}

@defparam[abbreviate-given-names abbreviate? any/c]{
  Shortens given names in calls to @racket[author] and @racket[make-bib]
  to just the first initial when the parameter value is not @racket[#f].
  Otherwise, does not change the author names.

  Defaults to @racket[#f].

  @history[#:added "1.5"]
}

@defparam[url-rendering rendering-function (-> string? any)]{
  Accepts a URL as a string and renders it for use in a bibliography entry.

  Defaults to @racket[(λ (url) (link url (make-element 'url (list url))))].

  @history[#:added "1.39"]
}

@defparam[doi-rendering rendering-function (-> string? any)]{
  Accepts a DOI as a string, such as @racket["10.1145/3158140"],
  and renders it for use in a bibliography entry.

  Defaults to a function that renders the DOI as @litchar{doi:}
  followed by the DOI, hyperlinked to @litchar{https://doi.org/} plus the DOI.
  As with @racket[url-rendering], the DOI text uses the @racket['url] style,
  so that LaTeX output can break a long DOI across lines.

  @history[#:added "1.49"
           #:changed "1.71" @elem{Changed the default to render the DOI text
                                  with the @racket['url] style.}]
}
