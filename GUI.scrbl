#lang scribble/manual
@;----------------------------------------------------------------------------------------------------
@(require scribble/base scribble/core scribble/eval racket
   #; (only-in "GUI.rkt" vp-width vp-height)
   (for-label "GUI.rkt" racket
     (only-in typed/racket Setof Natural Sequenceof Index))
   (for-syntax racket))
@(define-for-syntax local #f)
@(printf "Directory: ~s~n" (path->string (current-directory)))
@(flush-output)
@(define-syntax-rule
   (Interaction x ...)
   (interaction/no-prompt
     #:eval
     (make-base-eval
       #:pretty-print? #f
       #:lang
       '(begin
          (require racket)
          (print-reader-abbreviations #f)))
     x ...))
@(define-syntax-rule
   (Interaction* x ...)
   (interaction/no-prompt #:eval evaller x ...))
@(define (make-evaller)
   (make-base-eval
     #:pretty-print? #f
     #:lang
     '(begin
        (require racket)
        (print-reader-abbreviations #f))))
@(define-syntax (Defmodule stx)
   (if local
     #'(defmodule "GUI.rkt" #:packages ())
     #'(defmodule tower-of-hanoi/GUI #:packages ())))
@(define (reset-Interaction*) (set! evaller (make-evaller)))
@(define-syntax (ignore stx) #'(void))
@(define evaller (make-evaller))
@(define nb nonbreaking)
@(define ↑ superscript)
@(define ↓ subscript)
@(define lb linebreak)
@(define(minus) (larger (tt "-")))
@title[#:version ""]{Tower of Hanoi}
@author{Jacob J. A. Koot}
@(Defmodule)
@section[#:style '(unnumbered)]{Introduction}
The @hyperlink["https://en.wikipedia.org/wiki/Tower_of_Hanoi"]{Tower of Hanoi} is a game.
It has three vertical pegs, one at the left, one in the middle and one at the right.
It has a number of disks.
The disks have different diameters and a hole in the center.
They are put at the pegs.
Initially all disks are at the peg at the left,
forming a conical tower with the disks in order of decreasing size from bottom to top.
See the @elemref["figure"]{figure} below.
The goal of the game is to move all disks to the peg at the right by making
suc@element['roman ?-]ces@element['roman ?-]sive moves.
A move is made by taking the top disk of a non-empty peg and putting it on top at another peg
or just putting it there if the peg of
des@element['roman ?-]ti@element['roman ?-]na@element['roman ?-]tion has no disks.
However, @nb{it is} not allowed to put a disk upon a smaller one.
Hence, @nb{a disk} never rests upon a smaller one and
except while being moved it always is at a peg.
@section[#:style '(unnumbered)]{How to play}
@defproc[(tower-of-hanoi) void?]{
 Opens a GUI (graphical user interface) for playing the game of the
 @hyperlink["https://en.wikipedia.org/wiki/Tower_of_Hanoi"]{Tower of Hanoi}.
 @nb{It looks like this:}
 @elemtag["figure"]
 @image["gui-pict.gif" #:scale 0.50]
 The width of the GUI is 1540 pixels,
 the height 494 pixels,
 title bar and border not included.
 The user can instruct the GUI which action to take by clicking one of the blue buttons
 or nearby a peg.
 The actions are described in the sections to follow.
 A button can temporarily be disabled when not applicable during the current action,
 in which case it turns white.
 For some actions the GUI asks a question in a separate modal dialog.
 While a modal dialog is open,
 mouse@element['roman ?-]clicks other than in the dialog are ignored.}
@defparam[idle-limit time (integer-in 1 10080) #:value 10]{
 When the GUI is waiting for a mouse@element['roman ?-]click or an answer to a modal dialog
 but receives no response within @racket[time] minutes, the GUI aborts.
 Within the GUI the limit can be adjusted by means of
 the @seclink["Idle limit"]{idle limit} button.
 10080 minutes is a week.}
@subsection[#:tag "Height"]{Height}
Opens a modal dialog for selection of the desired number of disks,
at least one, at most ten.
Initially the height is 10.
@subsection[#:tag "Mode" ""]{Mode}
Opens a modal dialog for selection of the mode, which is manual, short, long or circular.
Initially the mode is manual.
This mode is not included in the dialog.
The GUI starts in manual mode and actions short,
long and circular return to manual mode after completion or @seclink["Cancel"]{cancelation}.

In manual mode the user is supposed to click the @seclink["Peg n"]{peg} button
the disk is to be taken from followed by a click on the @seclink["Peg n"]{peg} button of
des@element['roman ?-]ti@element['roman ?-]na@element['roman ?-]tion.
In stead of clicking a @seclink["Peg n"]{peg} button one can click nearby the corresponding peg.
The disk selected to be moved is colored red.
@nb{The selection} can be canceled by clicking nearby the peg were it is
or clicking the corresponding @seclink["Peg n"]{peg} button
or by clicking the @seclink["Cancel"]{cancel} button.
An attempt to make an illegal move is ignored.

In short mode the disks are moved by the GUI to the peg at the right
with the least possible number of moves,
at most @tt{2@↑{h}-1} moves, where @tt{h} is the @seclink["Height"]{height}.
Exactly @tt{2@↑{h}-1} moves when starting with all disks at @seclink["Peg n"]{peg} 0 or 1.
The shortest way is uniquely defined for every distribution of disks to start with. 

When the long mode is selected, first all disks are placed at the peg at the left and
subsequently moved to the peg at the right with the largest number of moves possible
without passing any distribution of disks more than once.
@tt{3@↑{h}-1} moves, where @tt{h} is the @seclink["Height"]{height}.
In fact every legal distribution of disks is visited.
@nb{The sequence} of moves is uniquely defined.
@ignore{
 @note{Starting from an arbitrary distribution of disks and moving all of them to the same peg with as
  many moves as possible without traversing a distribution more than once,
  there always is at least one way to do that,
  possibly less than @tt{3@↑{h}@[minus]1} moves,
  but from some distributions there are two distinct ways with the same number of moves,
  one moving the largest disk to be moved twice and one with moving that disk once.}}
When the circular mode is selected, first all disks are placed at the peg at the left and
subsequently moved such as to pass exactly once along every legal distribution of disks and finishing
with all disks at the peg started from.
@tt{3@↑{h}} moves, where @tt{h} is the @seclink["Height"]{height}.
@nb{The sequence} of moves is uniquely defined when we ignore the fact that the moves can be made
in reversed order too.

The short, long and circular mode can be aborted by clicking the
@seclink["Reset"]{reset} or @seclink["Cancel"]{cancel} button,
which make the GUI return to manual mode.
@subsection[#:tag "Delay"]{Delay}
The delay is specified by means of a modal dialog.
It is either @tt{click} or a non-negative real number
written with not more than 6 characters.
It applies to @seclink["Mode"]{modes} short, long and circular.
The initial value is @tt{click}.

When the delay is @tt{click} a move is made after each mouse@element['roman ?-]click
at arbitrary position in the window of the GUI
but not on the @seclink["Reset"]{reset} or @seclink["Cancel"]{cancel} button,
which terminate the @seclink["Mode"]{modes} short, long and circular
and return to manual @seclink["Mode"]{mode}.

If the delay is a non-negative real number, say d,
the GUI waits d seconds between successive moves.
In fact the delay is d+ε seconds,
ε being the minimum time for a single move,
which is the non-zero real time the GUI needs to make a move.
ε depends on your CPU and GPU and the load by other programs. It may be about 1 ms.
@subsection[#:tag "Idle limit"]{Idle limit}
Opens a dialog to adjust the idle limit in minutes.
When the GUI is waiting for a mouse@element['roman ?-]click or an answer to a dialog but
does not receive such click or answer within idle limit minutes, it halts.
The initial idle limit is collected from parameter @racket[idle-limit].
The limit must be an exact positive integer less than or equal to 10080,
which taken as a number of minutes is @nb{a week}.
@subsection[#:tag "Reset"]{Reset}
Puts all disks at the peg on the left.
May cancel a current action in order to return to @seclink["Mode"]{mode} manual.
@subsection[#:tag "Setup"]{Setup}
Removes all disks and subsequently places disks at the pegs in a
distribution chosen by the user.
Disks are placed in order of decreasing size.
@nb{The user} is supposed to click a @seclink["Peg n"]{peg} button or nearby the corresponding peg
indicating where each next disk is to be placed.
Requires @seclink["Height"]{height} such clicks.
Click the @seclink["Reset"]{reset} or @seclink["Cancel"]{cancel} button to cancel setup.
@subsection[#:tag "Quit"]{Quit}
Closes and terminates the GUI after asking for confirmation in a modal dialog.
Does nothing if not confirmed.
@(define (note . x) (inset (apply smaller x)))
@(define (inset . x) (apply nested #:style 'inset x))
@note{The GUI can always be terminated immediately by means of a break.
 The window of the GUI can be closed by means of the close button in the title bar
 (at the top-right corner),
 but this does not immediately terminate procedure @racket[tower-of-hanoi]
 because it will keep waiting for a mouse@element['roman ?-]click.
 However, after closing the GUI window, no such mouse@element['roman ?-]click can be made.
 Never@element['roman ?-]the@element['roman ?-]less, the GUI eventually will terminate.
 See the @seclink["Idle limit"]{idle limit} button and parameter @racket[idle-limit].
 A modal dialog may remain opened and can be answered,
 but eventually the GUI will need a mouse@element['roman ?-]click other than an answer to a dialog.}
@subsection[#:tag "Cancel"]{Cancel}
This button is activated for actions that can be canceled.
It returns to manual @seclink["Mode"]{mode} and
may have the side effect of @seclink["Reset"]{resetting} the disks at the pile at the left.
@subsection[#:tag "Peg n"]{Pegs 0, 1 and 2}
Used to make moves manually and for @seclink["Setup"]{setup} of a distribution of disks.
@nb{The same} can be done by clicking nearby the corresponding peg.
@subsection[#:tag "Compute"]{Compute}
Calculates a move of the shortest, longest or circular path
starting and finishing with all disks on one peg.
Optionally the distribution of disks obtained after the move is computed too.
Opens two dialog boxes.
The first one is for information only and can be suppressed.
The second one wants the following data:
@inset[@tabular[
 (list
   (list @tt{mode}
     @list[
 "Letter: "@tt{S}" or "@tt{s}" for short,
 "@tt{L}" or "@tt{l}" for long and
 "@tt{C}" or "@tt{c}" for circular."])
   (list @tt{h} "number of disks: exact positive integer.")
   (list @tt{m} "move number: expression yielding a positive exact integer.")
   (list @tt{f} @list["starting peg: "@tt{0}", "@tt{1}" or "@tt{2}"."])
   (list @tt{t}
     @list["destination peg: "@tt{0}", "@tt{1}" or "@tt{2}" but not the same as the starting peg."]))
 #:column-properties '(center left)
 #:sep (hspace 2)]]
Given mode @tt{S}, @tt{L} or @tt{C},
the resulting distribution of disks among the pegs is computed and shown.
This distribution is not computed with modes @tt{s}, @tt{l} and @tt{c}.
If @tt{m} not already is a an exact positive integer,
it is assumed to be an expression and is evaluated with procedure @racket[eval] in a
@seclink["Namespaces" #:doc '(lib "scribblings/reference/reference.scrbl")]{base-namespace}
to which variable @tt{h} is added.
Moves are counted starting @nb{from 1.}
The move number @tt{m} and height @tt{h} must satisfy the following inequalities:
@inset{@tabular[
 (list
   (list "Short mode" @tt{1≤m<2@↑{h}})
   (list "Long mode" @tt{1≤m<3@↑{h}})
   (list "Circular mode" @tt{1≤m≤3@↑{h}}))
 #:sep (hspace 1)]}
The data provided by the user are memorised between successive compute actions and between
successive calls to procedure @racket[tower-of-hanoi].
There is no limit to the number of disks, but with a very large height, say a million disks,
the computation of the resulting distribution of disks can take some time,
involving exact numeric operations on very large numbers,
about 10@↑[@(format "~s" (order-of-magnitude (expt 3 1000000)))].
@nb{For reasonable} heights, say up to 10000 disks,
the computation is fast because it is not recursive in the sense that
it does not depend on preceding moves or solutions with less disks.
For a circular path the des@element['roman ?-]ti@element['roman ?-]na@element['roman ?-]tion
determines the order of visited distributions with all disks at one peg: starting peg,
des@element['roman ?-]ti@element['roman ?-]na@element['roman ?-]tion peg,
the remaining third peg and finally back to the starting peg.
For example:
@inset{@tt{C 100000 (* 2 (expt 3 (sub1 h))) 0 1}}
Shows:
@inset{@image["C100000.gif" #:scale 0.75]}
After this move all 100000 disks are at peg 2. Not all of the resulting@(lb)
distribution of disks is visible but can be seen by scrolling down.
@note{The computation of the resulting distribution of disks is parallelized
 by means of threads. @nb{On my computer} with 6 cores, each core having 2 logical processors,
 and running at 3.80 GHz the above command takes about 2 minutes.}
@section[#:style '(unnumbered)]{Appendix}
@subsection{Basic observations.}
Let A, B and C be the three pegs and (A' B' C') a rearrangement of (A B C).
There are 3!=6 rearrangements:
@inset{(A B C) (A C B) (B C A) (B A C) (C A B) (C B A)}
the original (A B C) being included.
The rearrangements correspond to a group of sym@element['roman ?-]metries
isomorphic to the symmetric group S@subscript{3},
also to the group of symmetries of an equi@element['roman ?-]lateral triangle (C@subscript{3v})
as becomes obvious when placing the pegs at the vertices of an equilateral triangle. 
A solution moving all disks from peg A' to peg C' can be obtained by consequently applying
the symmetry @nb{(A→A', B→B', C→C')}
to all moves of a solution of moving all disks from peg A to peg C.

Let @tt{h} be the number of disks. Number the disks from 0 up to but not including @tt{h}
in order of increasing diameter. The largest disk @tt{h@(minus)1} can be moved only when all other
disks are at the remaining third peg.

In order to move all smaller disks to the remaining third peg,
the same observation applies to these disks because
the presence of largest disk @tt{h@(minus)1} does not impede any move of the other disks
and its presence can be ignored.
Hence the problem of moving @tt{h} disks can be reduced to moving @tt{h@(minus)1} disks,
the case @tt{h=1} being trivial.

These observations easily lead to a recursive solution with the least number of moves.
Let @tt{a(h)} be this number of moves. We have the trivial base case @tt{a(1)=1}. Furthermore
@tt{a(h+1)=2a(h)+1} which implies @tt{a(h)=2@↑{h}@(minus)1}.
This shortest solution is unique. All other solutions require more moves.
@tabular[
 (list
   (list "Legend" @tt{m}
     (element #f
       (list
         "move number, starting from "
         @tt{1}
         ".")))
   (list "" @tt{h}
     (element #f
       (list
         "height of the tower, id est the number of disks. "
         @tt{h}
         ">"
         @tt{0}
         ".")))
   (list "" @tt{f}
     (element #f
       (list
         "starting peg, "
         @tt{0}
         ", "
         @tt{1}
         " or "
         @tt{2}
         ".")))
   (list "" @tt{t}
     (element #f
       (list
         "destination peg, "
         @tt{0}
         ", "
         @tt{1}
         " or "
         @tt{2}
         ", but "
         @tt{t}
         "≠"
         @tt{f} ".")))
   (list "" @tt{r}
     (element #f
       (list
         "remaining third peg, "
         @tt{r}"="@tt{3-f-t}
         ".")))
   (list "" @tt{d}
     (element #f
       (list
         "disk, "
         @tt{0} "≤"
         @tt{d}"<"
         @tt{h}
         ", in order of size, "
         @tt{0}
         " being the smallest disk.")))
   (list "" @tt{h@(minus)1} "number of disks smaller than the largest one")
   (list "" "" "also ordinal of the disk to be moved")
   (list "" @tt{distr} "distribution of disks among the pegs in order of increasing size"))
 #:sep (hspace 2)]
@inset{
 @Interaction*[
 (define (shortest-path h f t)
   (initialize h f)
   (short-path h f t)
   (print-path h f t 'Shortest)
   (check-path (sub1 (expt 2 h)) (car path) h t))
 (code:comment " ")
 (code:comment #,(smaller "Shortest path of h disks from peg f to peg t."))
 (code:comment " ")
 (define (short-path h f t)
   (when (> h 0)
     (define h-1 (sub1 h))
     (define r (- 3 f t))
     (short-path h-1 f r)
     (move-disk  h-1 f t)
     (short-path h-1 r t)))
 (code:comment " ")
 (code:comment #,(smaller "Check that the move is legal."))
 (code:comment #,(smaller "Move the disk."))
 (code:comment #,(smaller "Record the resulting distribution in variable path."))
 (code:comment #,(smaller "Record move and resulting distribution of disks."))
 (code:comment #,(smaller "Notice that the recorded path is in reversed order."))
 (code:comment " ")
 (define (move-disk d f t)
   (check-move d f t)
   (set! move-count (add1 move-count))
   (vector-set! distr d t)
   (set! path (cons (vector->list distr) path))
   (fprintf path-port " ~a    ~s    ~s    ~s   ~s~n"
     (~r move-count #:min-width 2) d f t distr))
 (code:comment " ")
 (code:comment #,(smaller "Raise error when attempting to make an illegal move."))
 (code:comment " ")
 (define (check-move d f t)
   (define r (- 3 f t))
   (unless
     (for/and ((d (in-range 0 d)))
       (= (vector-ref distr d) r))
     (error "illegal move")))
 (code:comment " ")
 (code:comment #,(smaller "Avoid the following variables to be passed around."))
 (code:comment " ")
 (define move-count "yet to be initialized")
 (define distr      "yet to be initialized")
 (define path-port  "yet to be initialized")
 (define path       "yet to be initialized")
 (code:comment " ")
 (code:comment #,(smaller "Initialize, in particular place all disks at pile f."))
 (code:comment " ")
 (define (initialize h f)
   (set! move-count 0)
   (set! distr (make-vector h f))
   (set! path-port (open-output-string))
   (set! path (list (vector->list distr))))
 (code:comment " ")
 (define (print-path h f t mode)
   (case mode
     ((Circular)
      (printf " ~n~s path with ~s disks~n" mode h)
      (printf "from peg ~s via peg ~s and ~s " f t (- 3 f t))
      (printf "back to peg ~s~n" f))
     (else
       (printf " ~n~s path with ~s disks~n" mode h)
       (printf "from peg ~s to peg ~s~n" f t)))
   (printf "Initial distribution ~s~n" (make-vector h f))
   (print-line)
   (printf "move disk from onto  distribution~n")
   (print-line)
   (display (get-output-string path-port))
   (print-line))
 (code:comment " ")
 (define (print-line)
   (printf "―――――――――――――――――――――――――――――――――~n"))
 (code:comment " ")
 (code:comment #,(smaller "Check the path length and the final distribution."))
 (code:comment #,(smaller "Also check that the path is not self-crossing."))
 (code:comment " ")
 (define (check-path expected-length final-distr h t)
   (unless (equal? final-distr (make-list h t))
     (error "Incorrect final distr."))
   (unless (= move-count expected-length)
     (error "Incorrect path length."))
   (when (check-duplicates path)
     (error "Self-crossing path")))
 (code:comment " ")
 (shortest-path 5 0 2)]}
The algorithm to move the disks such as to pass every
distribution of disks exactly once is simple too.
Let @tt{a(h)} be the number of moves required for @tt{h} disks.
As can easily be seen from the @seclink["Graphical representation"]{graphical representation}
of the game,
we have @nb{@tt{a(1)=2}} and @nb{@tt{a(h+1)=3a(h)+2}} and hence
@nb{@tt{a(h)=3@↑{h}@(minus)1}}.
@inset{
 @Interaction*[
 (define (longest-path h f t)
   (initialize h f)
   (long-path h f t)
   (print-path h f t 'Longest)
   (check-path (sub1 (expt 3 h)) (car path) h t))
 (code:comment " ")
 (define (long-path h f t)
   (when (> h 0)
     (define h-1 (sub1 h))
     (define r (- 3 f t))
     (long-path h-1 f t)
     (move-disk h-1 f r)
     (long-path h-1 t f)
     (move-disk h-1 r t)
     (long-path h-1 f t)))
 (code:comment " ")
 (longest-path 3 0 2)]}
The algorithm for the circular path passing all distributions of disks
is somewhat more complicated.
@inset{
 @Interaction*[
 (define (circular-path h f t)
   (initialize h f)
   (make-circular-path h f t)
   (unless (equal? (car path) (last path))
     (error "Path is not circular."))
   (code:comment #,(smaller "Remove the final distribution of disks"))
   (code:comment #,(smaller "in order to avoid that procedure check-path"))
   (code:comment #,(smaller "complains about a self-crossing path."))
   (code:comment #,(smaller "Notice that the path is in reversed order."))
   (define final-distr (car path))
   (set! path (cdr path))
   (check-path (expt 3 h) final-distr h f)
   (print-path h f t 'Circular))
 (code:comment " ")
 (define (make-circular-path h f t)
   (define h-1 (sub1 h))
   (define r (- 3 f t))
   (start-path  h-1 f r)
   (move-disk   h-1 f t)
   (long-path   h-1 r f)
   (move-disk   h-1 t r)
   (long-path   h-1 f t)
   (move-disk   h-1 r f)
   (finish-path h-1 t f))
 (code:comment " ")
 (define (start-path h f t)
   (unless (zero? h)
     (define h-1 (sub1 h))
     (define r (- 3 f t))
     (start-path h-1 f r)
     (move-disk  h-1 f t)
     (long-path  h-1 r t)))
 (code:comment " ")
 (define (finish-path h f t)
   (unless (zero? h)
     (define h-1 (sub1 h))
     (define r (- 3 f t))
     (long-path   h-1 f r)
     (move-disk   h-1 f t)
     (finish-path h-1 r t)))
 (code:comment " ")
 (circular-path 3 0 1)]}
@(reset-Interaction*)
The recursive method requires passing along all preceding moves when calculating which disk goes
from which peg to which peg during move @tt{m} and which distribution of disks among the pegs this
move produces. However, this computation can also be made without recursion on previous moves
or a solution with less disks. See section @elemref["non-recursive"]{Non recursive formulas}.
@subsection[#:tag "Graphical representation"]{Graphical representation}
Let @tt{h} be the number of disks.
@nb{The disks} can be distributed among the pegs in @tt{3}@↑{@tt{h}} ways.
@nb{The distributions} can be taken as the vertices of a connected graph
with the moves as bidirectional edges of length one.
Connectivity means that there is at least one path between every two vertices.
@nb{The graph} can be drawn such as to resemble a
@hyperlink["https://en.wikipedia.org/wiki/Sierpi%C5%84ski_triangle"]{Sierpińsky triangle}.
For example, for 5 disks:
@inset{@image["hanoi-whole-5.gif" #:scale 0.25]}
In contrast to a
@hyperlink["https://en.wikipedia.org/wiki/Sierpi%C5%84ski_triangle"]{Sierpińsky triangle}
@nb{the vertices} of the triangles of a Hanoi graph do not coincide with the vertices
of other triangles.
The vertices of two triangles are separated by at least one edge.
The three vertices of the largest triangle represent distributions with all disks at the same peg.
These have two edges only,
the two moving the smallest disk to one of the two empty pegs.
All other vertices of the graph represent distributions with at most one empty peg.
Such a vertex has three edges. Let Pa, Pb and Pc
be the three pegs in increasing order of the size of the disk on top.
If there is an empty peg, take that one as Pc.
There are three edges: Pa→Pb, Pa→Pc and Pb→Pc.
The graph has
@nb{@tt{(3(3@↑{h}@(minus)3)+3×2)/2)}} =
@nb{@tt{(3@↑{h+1}@(minus)@smaller{3})/2}}
edges because it has @tt{h}@↑{3} vertices, of which
@tt{h@↑{3}@(minus)3} have @nb{3 edges} and 3 vertices have 2 edges only.
The division by 2 is needed because every edge connects 2 vertices.
Because the dividend is even, the division yields an integer number.
The graphs also make clear that the length @tt{a(h)} of the longest path from one peg to another
peg is @nb{@tt{3@↑{h}@(minus)1}} for @nb{@tt{a(1)}=2} and @nb{@tt{a(h+1)=3a(h)+2}}.

Consider paths from a distribution of all disks at the same peg
to a distribution with all disks at another peg.
These distributions are represented by the vertices of the largest triangle.
The least number of moves required is @tt{h}@↑{2}@tt{-}1 with uniquely defined
sequence of moves. This is the short mode, in the graph shown by the sides of the largest triangle.

The largest number of moves without passing a distribution of disks among the pegs more than once
is @tt{h}@↑{3}@(minus)1, implying that every legal distribution is visited exactly once.
This is the long mode and is uniquely defined too.
For three disks with labels showing the positions (pegs)
of the disks from left to right in order of increasing disk size: 
@inset{@image["long-3.gif" #:scale 0.45]}
Another interesting way is the circular mode, moving the disks such as to visit all legal
distributions of disks among the pegs exactly once
and finishing with all disks on the starting peg.
This takes @tt{h}@↑{3} moves. @nb{The circular} mode is uniquely defined too when
disregarding the fact that the moves can be made in reversed order too. For three disks:
@inset{@image["circular3.gif" #:scale 0.45]}
@subsection{Number of paths}
The number of distinct non self-crossing paths from a distribution with all disks at the same peg
to one with all disks at another peg, those not passing all vertices included,
is a(n) with @nb{a(0)=1} and
@nb{a(n+1)=a(n)@↑{2}+a(n)@↑{3}}.
This is a very fast increasing sequence.
@nb{See @hyperlink["https://oeis.org/A125295"]{A125295} of @hyperlink["https://oeis.org/"]{OEIS}.}
@elemtag["non-recursive"]
@subsection{Non recursive formulas}
Regarding elementary arithmetic operations as non-recursive,
given height @tt{h}, starting peg @tt{f} and
des@element['roman ?-]ti@element['roman ?-]na@element['roman ?-]tion peg @tt{t},
all information about the @tt{m}@↑{th} move
along the shortest path from peg @tt{f} to peg @tt{t}
and the resulting distribution of disks
can be computed without recursion, in particular without recursion on previous moves
or a solution with less disks.
Written in @hyperlink["https://racket-lang.org/"]{Racket} as follows:
@elemtag["example" ""]
@tabular[
 (list
   (list "Legend" @tt{m}
     (element #f
       (list
         "move number, starting from "
         @tt{1}
         ".")))
   (list "" @tt{h}
     (element #f
       (list
         "height of the tower, id est the number of disks. "
         @tt{h}
         ">"
         @tt{0}
         ".")))
   (list "" @tt{f}
     (element #f
       (list
         "starting peg, "
         @tt{0}
         ", "
         @tt{1}
         " or "
         @tt{2}
         ".")))
   (list "" @tt{t}
     (element #f
       (list
         "destination peg, "
         @tt{0}
         ", "
         @tt{1}
         " or "
         @tt{2}
         ", but "
         @tt{t}
         "≠"
         @tt{f} ".")))
   (list "" @tt{d}
     (element #f
       (list
         "disk, "
         @tt{0} "≤"
         @tt{d}"<"
         @tt{h}
         ", in order of size, "
         @tt{0}
         " being the smallest disk."))))
 #:sep (hspace 2)]
@Interaction*[
 (define (exp2 n        ) (arithmetic-shift 1 n))
 (define (mod2 n        ) (bitwise-and n 1))
 (define (mod3 n        ) (modulo n 3))
 (define (pari n        ) (add1 (mod2 (add1 n))))
 (define (rotd   h d f t) (mod3 (* (- t f) (pari (- h d)))))
 (define (rotr   h   f t) (rotd h 0 t f))
 (define (mcnt m   d    ) (quotient (+ m (exp2 d)) (exp2 (add1 d))))
 (define (thrd m h   f t) (mod3 (+ f (* m (rotr h f t)))))
 (define (onto m h   f t) (mod3 (- (thrd m h f t) (rotd h (disk m) f t))))
 (define (from m h   f t) (mod3 (+ (thrd m h f t) (rotd h (disk m) f t))))
 (define (posi m h d f t) (mod3 (+ f (* (rotd h d f t) (mcnt m d)))))
 (define (disk m        ) (sub1 (integer-length (bitwise-xor m (sub1 m)))))]
@tt{(disk m)} identifies the disk being moved during move @tt{m}
and is the number of times @tt{m} can be divided by @tt{2}.
@tt{from}, @tt{onto} and @tt{thrd} are the
peg the disk is taken from, the peg it is moved to and the remaining third peg.
@tt{posi} computes the position of disk @tt{d} after move @tt{m}.
@nb{@tt{mcnt}} computes the number times disk @tt{d} would have been moved right after move @tt{m}
when passing the path from the start.
@Interaction*[
 (time
   (define h 80)
   (define N-Avogadro #e6.02214076e23)
   (define f 0)
   (define t 2)
   (printf "Move number              : ~a~n"
     (~s N-Avogadro #:min-width 25 #:align 'right))
   (printf "Length of the whole path : ~a~n"
     (~s (sub1 (expt 2 h)) #:min-width 25 #:align 'right))
   (printf "Number of disks  : ~s~n" h                      )
   (printf "Starting peg     : ~s~n" f                      )
   (printf "Destination peg  : ~s~n" t                      )
   (printf "Disk to be moved : ~s~n" (disk N-Avogadro)      )
   (printf "From peg         : ~s~n" (from N-Avogadro h f t))
   (printf "Onto peg         : ~s~n" (onto N-Avogadro h f t))
   (printf "Thrd peg         : ~s~n" (thrd N-Avogadro h f t))
   (printf "Resulting distribution of disks in increasing~n")
   (printf "order their sizes. (List of peg ordinals)~n")
   (for ((d (in-range 80)))
     (when (= d 40) (newline))
     (printf "~s" (posi N-Avogadro h d f t)))
   (newline)
   (printf "~nTimes in ms: "))]
@;@(reset-Interaction*)
Similar formulas exist for the longest non-selfcrossing path from @tt{f} to @tt{t}:
@Interaction*[
 (define (exp3 n      ) (expt        3 n))
 (define (mod3 n      ) (modulo      n 3))
 (define (mod4 n      ) (bitwise-and n 3))
 (define (thrd m   f t) (if (odd? m) t f))
 (define (onto m h f t) (posi m (disk m) f t))
 (define (from m h f t) (- 3 (onto m h f t) (thrd m f t)))
 (define (disk m) (if (zero? (mod3 m)) (add1 (disk (quotient m 3))) 0))
 (code:comment " ")
 (code:comment "(disk m) is recursive.")
 (code:comment #,(list "It is possible, to make it non-recursive. "
                   @elemref["nonrrec-disk"]{See below}))
 (code:comment " ")
 (define (posi m d f t)
   (case (mod4 (mcnt m d))
     ((0) f)
     ((1 3) (- 3 f t))
     ((2) t)))
 (code:comment " ")
 (define (mcnt m d)
   (+
     (* 2 (quotient m (exp3 (add1 d))))
     (mod3 (quotient m (exp3 d)))))]
The following example resembles the one for the shortest path,
but the differences are such that making a procedure that can handle both examples
would make the code less easy to read.
@Interaction*[
 (time
   (define h 80)
   (define N-Avogadro #e6.02214076e23)
   (define f 0)
   (define t 2)
   (printf "Move number              : ~a~n"
     (~s N-Avogadro #:min-width 39 #:align 'right))
   (printf "Length of the whole path : ~a~n"
     (~s (sub1 (expt 3 h)) #:min-width 39 #:align 'right))
   (printf "Number of disks  : ~s~n" h                      )
   (printf "Starting peg     : ~s~n" f                      )
   (printf "Destination peg  : ~s~n" t                      )
   (printf "Disk to be moved : ~s~n" (disk N-Avogadro)      )
   (printf "From peg         : ~s~n" (from N-Avogadro h f t))
   (printf "Onto peg         : ~s~n" (onto N-Avogadro h f t))
   (printf "Thrd peg         : ~s~n" (thrd N-Avogadro   f t))
   (printf "Resulting distribution of disks in increasing~n")
   (printf "order their sizes. (List of peg ordinals)~n")
   (for ((d (in-range 80)))
     (when (= d 40) (newline))
     (printf "~s" (posi N-Avogadro d f t)))
   (printf "~nTimes in ms: "))]
The formulas are used for button @seclink["Compute"]{compute} only.
When walking a whole path, recursion is faster because it can use information about
what happened during previous moves,
but when wanting the information for one move only, for example
move 6.02214076×10@↑{23}
@hyperlink["https://en.wikipedia.org/wiki/Avogadro_constant"]{(Avogadro's number)}
for a tower of 80 disks,
the formulas produce results instantaneously without the need to pass along previous moves.
See the @elemref["example"]{examples above}.
@elemtag["nonrrec-disk" ""]
@note{A non-recursive version of procedure disk when regarding exponentiation and
 computation of a logarithm as non-recursive.
 Works for m up to 3@↑{5×10@↑{7}}, probably even much more,
 but is not guaranteed to work for every m because of the use of logarithms, which can be inexact.
 I consulted AI (Gemini 4 Hydrogen) but it gave a wrong answer.
 I have used the answer as a hint.}
@inset{
 @racketblock0[
 (define (alternative-disk m)
   (define (#,(↑"3")log x) (inexact->exact (log x 3)))
   (round (#,(↑ "3")log (gcd m (expt 3 (ceiling (#,(↑ "3")log m)))))))]}
@subsection{Counting distributions}
Let h be the number of disks, h≥3.
A distribution of these h disks can have one or two empty pegs.
Obviously there are three distributions with two empty pegs.
There are three ways to select two pegs out of three
and 2@↑{h} ways to distribute the disks among these two pegs.
However, two of these distributions leave the other peg empty.
Hence given a selection of the two pegs we find @nb{2@↑{h}@(minus)2} distributions and
because the two pegs can be chosen in three ways, we find a total of @nb{3(2@↑{h}@(minus)2)}
distributions with one peg empty.
@nb{The total} number of distributions is 3@↑{h}. Hence there are
@nb{3@↑{h}@(minus)3(2@↑{h}@(minus)2)@(minus)3} distributions without empty peg.
Contemplating separately all distributions for h=1 and h=2,
the formulas appear to be correct for these two cases too,
although this does not follow from the above deduction.

@bold{@larger{@larger{The end}}}
@(collect-garbage)