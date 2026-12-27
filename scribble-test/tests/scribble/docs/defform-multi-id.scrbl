#lang scribble/manual
@(require (for-label racket/base
                     "defform-multi-id-ex.rkt"))

@defmodule["defform-multi-id-ex.rkt" #:packages ()]

@defform[#:link-target? #f
         #:id [(point) (list #'point)]
         (point (x
                 y))]{
Control: every listed id appears in the form.
}

@defform[#:id [(point point? point-x point-y)
               (list #'point #'point? #'point-x #'point-y)]
         (point (x
                 y))]{
Ids that do not appear in the form add no width to its continuation lines.
}

@defform[#:link-target? #f
         #:id [(point point? point-x point-y)
               (list #'point #'point? #'point-x #'point-y)]
         (point (x
                 y))]{
Same, without a link target: the ids that do not appear are not typeset.
}

@defform*[#:link-target? #f
          #:id [(point point?) (list #'point #'point?)]
          [(point x)
           (point? y)]]{
An id that appears only in a later form is still shown there.
}
