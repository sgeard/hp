# kate: syntax Tcl/Tk;
# Tests for mdview.tcl: the Markdown reader and the heading structure under
# plain tclsh; the viewer where Tk can start (constraint tk), on small
# documents written here.

package require tcltest
namespace import tcltest::*

source [file join [file dirname [file normalize [info script]]] mdview.tcl]

# --- Markdown -----------------------------------------------------------------

test md-1 {paragraph lines join; blank line ends a paragraph} {
    dict get [md::parse "one\ntwo\n\nthree"] blocks
} {{p {{{} {one two}}}} {p {{{} three}}}}

test md-2 {headings with level, names and anchor; the title} {
    set d [md::parse "# Title\n\n## Big Thing\n<!-- topics: big thing -->\ntext"]
    list [dict get $d title] [dict get $d blocks]
} {Title {{h 1 {{{} Title}} {} title {}} {h 2 {{{} {Big Thing}}} {big thing} big-thing {}} {p {{{} text}}}}}

test md-2b {names: is the same as topics:} {
    lindex [dict get [md::parse "## A\n<!-- names: a alpha -->"] blocks] 0 3
} {a alpha}

test md-3 {code block kept verbatim, markup and all} {
    dict get [md::parse "```\n  a **b**\n# c\n```"] blocks
} {{pre {{  a **b**} {# c}}}}

test md-4 {list items, with a continuation line} {
    dict get [md::parse "- one\n  more\n- two\n\nafter"] blocks
} {{list {{{{} {one more}}} {{{} two}}}} {p {{{} after}}}}

test md-5 {table: separator row dropped, cells trimmed into runs, \| and code bars kept} {
    dict get [md::parse "| a | b |\n|---|---|\n| `x|y` | c\\|d |"] blocks
} {{table {{{{{} a}} {{{} b}}} {{{code x|y}} {{{} c|d}}}}}}

test md-6 {inline runs: styles, and links with their target} {
    md::inline {a **b** *c* `d` [e](#f) g}
} {{{} {a }} {bold b} {{} { }} {italic c} {{} { }} {code d} {{} { }} {{} e f} {{} { g}}}

test md-7 {anchor as GitHub makes it} {
    md::anchor {Power (`^x`) and Roots!}
} {power-x-and-roots}

# --- the heading structure ------------------------------------------------------

# A document with three levels
set ::tdoc [md::parse [join {
    {# T}
    {## Functions}
    {<!-- topics: functions func -->}
    {### Trigonometric}
    {<!-- topics: trig -->}
    {#### tan}
    {<!-- topics: tan tangent -->}
    {#### tanh}
    {<!-- topics: tanh -->}
    {### Logs}
    {<!-- topics: logs -->}
    {## Fix}
    {<!-- topics: fix -->}
    {text}
} \n]]

proc tlook {topic} {
    set r [mdview::lookup $::tdoc $topic]
    if {[dict get $r status] eq {ok}} {
        return [mdview::path $::tdoc [dict get $r index]]
    }
    list [dict get $r status] [dict get $r part] \
        [lmap k [dict get $r candidates] {mdview::path $::tdoc $k}]
}

test look-1 {top level, exact} {tlook functions} functions
test look-2 {alias gives the canonical path} {tlook func-trig} functions-trig
test look-3 {three levels} {tlook functions-trig-tan} functions-trig-tan
test look-4 {exact beats prefix: tan is not ambiguous with tanh} {
    tlook func-tr-tan
} functions-trig-tan
test look-5 {unique prefix at each level} {tlook fu-tr-tanh} functions-trig-tanh
test look-6 {ambiguous prefix lists the candidates} {
    tlook f
} {ambiguous f {functions fix}}
test look-7 {ambiguous at a lower level} {
    tlook functions-trig-ta
} {ambiguous ta {functions-trig-tan functions-trig-tanh}}
test look-8 {unknown lists the siblings} {
    tlook functions-zz
} {unknown zz {functions-trig functions-logs}}
test look-9 {case does not matter} {tlook FUNCTIONS-Trig} functions-trig
test look-10 {sections and neighbours} {
    set i [dict get [mdview::lookup $::tdoc functions-trig] index]
    list [mdview::section_end $::tdoc $i] \
        [mdview::path $::tdoc [mdview::sibling $::tdoc $i 1]] \
        [mdview::sibling $::tdoc $i -1] \
        [mdview::path $::tdoc [mdview::parent $::tdoc $i]]
} {5 functions-logs {} functions}
test look-11 {peers: same level, same enclosing section} {
    set at {}
    foreach t {functions functions-trig functions-trig-tanh} {
        set i [dict get [mdview::lookup $::tdoc $t] index]
        lappend at [lmap k [mdview::peers $::tdoc $i] {mdview::path $::tdoc $k}]
    }
    set at
} {{functions fix} {functions-trig functions-logs} {functions-trig-tan functions-trig-tanh}}
test look-12 {heading text and anchors} {
    set i [mdview::find_anchor $::tdoc trigonometric]
    list [mdview::heading_text $::tdoc $i] [mdview::find_anchor $::tdoc nowhere]
} {Trigonometric {}}

# --- finding a heading by what was typed -----------------------------------------

# Keys, a name used twice, and text to search
set ::kdoc [md::parse [join {
    {# T}
    {## Operators}
    {<!-- topics: operators ops -->}
    {### Hypotenuse}
    {<!-- topics: hypot length -->}
    {<!-- commands: || len -->}
    {The hypotenuse of a right-angled triangle.}
    {### Negate}
    {<!-- topics: negate -->}
    {<!-- commands: -- R -->}
    {Changes the sign.}
    {## Display}
    {<!-- topics: display fix -->}
    "<!-- commands: fix# m#+ \{ \[ -->"
    {Decimal places are set here.}
    {### Rolling}
    {<!-- topics: rolling length display -->}
    {<!-- commands: r -->}
    {- rolls the stack}
    {- a Triangle of numbers}
    {## Memories}
    {<!-- topics: memories -->}
    {```}
    {12 st0 rc0}
    {```}
} \n]]

proc kfind {text} {
    set r [mdview::resolve $::kdoc $text]
    switch -- [dict get $r status] {
        ok      { return [mdview::path $::kdoc [dict get $r index]] }
        several { return [list several [lmap k [dict get $r candidates] {mdview::path $::kdoc $k}]] }
        path    { return [list path [dict get $r lookup status]] }
        found   { return [list found [lmap h [dict get $r hits] {mdview::path $::kdoc [lindex $h 0]}]] }
    }
    return unknown
}

test find-1 {keys are read apart from names, punctuation and all} {
    set i [dict get [mdview::lookup $::kdoc display] index]
    list [lindex [mdview::block $::kdoc $i] 3] [mdview::keys $::kdoc $i]
} {{display fix} {fix# m#+ \{ {[}}}
test find-2 {a key as typed} {kfind ||} operators-hypot
test find-3 {a key with dashes is not a path} {kfind --} operators-negate
test find-4 {a key keeps its case} {list [kfind R] [kfind r]} {operators-negate display-rolling}
test find-5 {a key in another case, when none has that case} {kfind LEN} operators-hypot
test find-6 {# is one digit} {
    list [kfind fix3] [kfind m7+] [kfind m+] [kfind fix12]
} {display display unknown unknown}
test find-7 {brackets and braces} {list [kfind \{] [kfind \[]} {display display}
test find-8 {a name at any depth} {kfind negate} operators-negate
test find-9 {a name used twice lists both} {
    kfind length
} {several {operators-hypot display-rolling}}
test find-10 {a name used at the top wins there} {kfind display} display
test find-11 {a path still works, with its prefixes} {kfind op-hyp} operators-hypot
test find-12 {a path that fails below its first part} {
    kfind operators-zz
} {path unknown}
test find-13 {the start of a name or a key} {
    list [kfind neg] [kfind mem] [kfind ro]
} {operators-negate memories display-rolling}
test find-14 {a start shared by several} {
    kfind le
} {several {operators-hypot display-rolling}}
test find-15 {the text is searched last} {kfind triangle} {found {operators-hypot display-rolling}}
test find-16 {nothing} {kfind zebra} unknown

proc ksearch {words} {
    lmap h [mdview::search $::kdoc $words] {
        list [mdview::path $::kdoc [lindex $h 0]] [lindex $h 1]
    }
}
test search-1 {a word, in any case, with its line} {
    ksearch SIGN
} {{operators-negate {Changes the sign.}}}
test search-2 {every word must be there} {
    list [ksearch {triangle right}] [ksearch {triangle zebra}]
} {{{operators-hypot {The hypotenuse of a right-angled triangle.}}} {}}
test search-3 {a section's text stops at the next named heading} {
    ksearch decimal
} {{display {Decimal places are set here.}}}
test search-4 {lists and code blocks are searched} {
    ksearch {st0}
} {{memories {12 st0 rc0}}}
test search-5 {a heading that has the word comes first} {
    lmap h [ksearch hypot] {lindex $h 0}
} {operators-hypot}
test search-6 {a match in the heading alone shows the heading} {
    ksearch rolling
} {{display-rolling Rolling}}
test search-7 {a long line is cut round the word} {
    set long "[string repeat {word } 30]needle [string repeat { more} 30]"
    set e [mdview::excerpt $long [string first needle $long] 40]
    list [expr {[string length $e] <= 42}] [expr {[string first needle $e] > 0}] \
        [string index $e 0] [string index $e end]
} [list 1 1 … …]

# --- the viewer (needs Tk) --------------------------------------------------------

testConstraint tk [expr {![catch {package require Tk}]}]

# Functions has Trig (tan, tanh) and Logs; a link to Logs; Fix after
set ::vdoc [md::parse [join {
    {# T}
    {## Functions}
    {<!-- names: functions -->}
    {See [the logs](#logs) and **strong** words.}
    {### Trig}
    {#### tan}
    {tangent text}
    {#### tanh}
    {hyperbolic text}
    {### Logs}
    {log text}
    {- an item}
    {| a | bb |}
    {|---|---|}
    {| ccc | d |}
    {## Fix}
    {<!-- names: fix -->}
    {fix text}
} \n]]

if {[testConstraint tk]} {
    wm withdraw .
    set ::tw [text .t]
    set ::v [mdview::Viewer new $::tw -longpress 50]
    $::v document $::vdoc
}

proc vh {text} {
    foreach i [mdview::headings $::vdoc] {
        if {[mdview::heading_text $::vdoc $i] eq $text} { return $i }
    }
}
proc all {} {
    $::v clear
    $::v render 0 [llength [dict get $::vdoc blocks]]
    $::v done
}
proc visible {} { $::tw get -displaychars 1.0 end-1c }
proc shown {} { $::tw get 1.0 end-1c }

test view-1 {render: headings with markers, lists, tables padded} -constraints tk -body {
    all
    set t [shown]
    list [string match "T\n\u25be \u25b8 Functions\n*" $t] \
        [string match "*\u2022 an item\n*" $t] [string match "*a    bb\nccc  d\n*" $t] \
        [string match "*\u25be Functions*" [visible]]
} -result {1 1 1 1}

test view-2 {a style's font merges with an enclosing one} -constraints tk -body {
    $::v clear
    $::v put x h2 bold
    $::v done
    list [expr {"font:h2+bold" in [$::tw tag names 1.0]}] \
        [font actual [$::tw tag cget font:h2+bold -font] -weight] \
        [expr {abs([font actual [$::tw tag cget font:h2+bold -font] -size]) > \
               abs([font actual [$::tw cget -font] -size])}]
} -result {1 bold 1}

test view-3 {styles can be added and changed by the client} -constraints tk -body {
    $::v style note -foreground #a01010
    $::v style note -background #ffffff
    list [$::tw tag cget note -background] [$::v style note]
} -result {{#ffffff} {-foreground #a01010 -background #ffffff}}

test view-4 {zoom resizes every font, within limits} -constraints tk -body {
    set f [$::tw cget -font]
    set before [font actual $f -size]
    $::v zoom 1.5
    set bigger [expr {abs([font actual $f -size]) > abs($before)}]
    foreach k {1 2 3 4 5 6 7 8 9 10} { $::v zoom 0.5 }
    set floor [$::v zoom]
    $::v zoom [expr {1.0/0.6}]
    list $bigger $floor
} -result {1 0.6}

test view-5 {a link goes to its heading by default, unfolding it} -constraints tk -body {
    all
    $::v fold [vh Functions] 1
    set hit {}
    foreach t [$::tw tag names] {
        if {[string match l:* $t] && [$::tw get {*}[$::tw tag ranges $t]] eq {the logs}} {
            set hit [$::v link_command $t]
        }
    }
    uplevel #0 $hit
    list [lrange $hit 1 end] [$::v folded [vh Functions]]
} -result {{goto logs} 0}

test view-6 {-onlink and -headingextra hooks} -constraints tk -body {
    set v2 [mdview::Viewer new [text .t2] -onlink {lappend ::got} \
        -headingextra {apply {{v i} { $v put " #$i" }}}]
    $v2 document $::vdoc
    $v2 clear
    $v2 render 0 3
    set t [.t2 get 1.0 end-1c]
    set ::got {}
    foreach tag [.t2 tag names] {
        if {[string match l:* $tag]} { uplevel #0 [$v2 link_command $tag] }
    }
    $v2 destroy
    destroy .t2
    # Functions' section is cut off at block 3, so it does not fold
    list [string match "T #0\nFunctions #1\n*" $t] $::got
} -result {1 logs}

test view-7 {image and window blocks, with a block style} -constraints tk -body {
    set img [image create photo -width 4 -height 4]
    set d [dict create title {} blocks [list [list image $img note] \
        [list window {apply {{tw} { label $tw.l -text hi }}}]]]
    $::v document $d
    $::v clear
    $::v render 0 2
    $::v done
    set r [list [llength [$::tw image names]] [expr {[llength [$::tw dump -window 1.0 end]] / 3}] \
        [expr {"note" in [$::tw tag names 1.0]}]]
    $::v document $::vdoc
    image delete $img
    set r
} -result {1 1 1}

# --- folding ------------------------------------------------------------------

test fold-1 {fold_below: an outline, deeper levels shut} -constraints tk -body {
    all
    $::v fold_below 2
    set t [visible]
    list [$::v folded [vh Functions]] [$::v folded [vh Trig]] [$::v folded [vh tan]] \
        [string match "*\u25b8 Trig\n\u25b8 Logs\n*" $t] [string match "*tangent*" $t] \
        [$::v foldable 0]
} -result {0 1 1 1 0 0}

test fold-2 {a heading whose section is cut off by the range does not fold} -constraints tk -body {
    $::v clear
    set i [vh Functions]
    $::v render $i [expr {$i + 1}]
    $::v render [expr {$i + 1}] [mdview::section_end $::vdoc $i]
    $::v done
    list [$::v foldable $i] [$::v foldable [vh Trig]] [$::v folded [vh Trig]]
} -result {0 1 0}

test fold-3 {a short press toggles the section} -constraints tk -body {
    all
    set i [vh Trig]
    $::v press $i 10 10
    $::v release
    set shut [list [$::v folded $i] [string match "*\u25b8 Trig*" [visible]]]
    $::v press $i 10 10
    $::v release
    list {*}$shut [$::v folded $i]
} -result {1 1 0}

test fold-4 {a long press folds every peer, and the release leaves them} -constraints tk -body {
    all
    set i [vh Trig]
    $::v press $i 10 10
    after 100 {set ::waited 1}
    vwait ::waited
    $::v release
    list [$::v folded [vh Trig]] [$::v folded [vh Logs]] [$::v folded [vh Functions]]
} -result {1 1 0}

test fold-5 {dragging cancels the press: no toggle} -constraints tk -body {
    all
    set i [vh Trig]
    $::v press $i 10 10
    $::v motion 10 40
    $::v release
    list [$::v folded $i] [$::v pressing]
} -result {0 0}

test fold-6 {Button-3 folds the peers} -constraints tk -body {
    all
    set i [vh tan]
    lrange [$::tw tag bind fh:$i <Button-3>] 1 end
} -result [list fold_peers 4]

test fold-7 {a shut section hides its open subsections; reopening shows them} -constraints tk -body {
    all
    $::v fold [vh Functions] 1
    set hidden [string match "*Trig*" [visible]]
    $::v fold [vh Functions] 0
    list $hidden [string match "*\u25be Trig*" [visible]] [string match "*tangent*" [visible]]
} -result {0 1 1}

test fold-8 {find searches folded text and unfolds the match} -constraints tk -body {
    all
    $::v fold_below 1
    set at [$::v find hyperbolic]
    list [expr {$at ne {}}] [$::v folded [vh tanh]] [$::v folded [vh Functions]] \
        [llength [$::tw tag ranges found]]
} -result {1 0 0 2}

test fold-9 {clear forgets the folds and links of the last view} -constraints tk -body {
    all
    $::v clear
    $::v done
    llength [lsearch -all -regexp [$::tw tag names] {^(l|f[hbos]):}]
} -result 0

test view-8 {a table wraps under the start of its last column, at any zoom} -constraints tk -body {
    all
    set at [$::tw search -exact ccc 1.0]
    set tags [$::tw tag names $at]
    set f [$::tw tag cget table -font]
    set ok1 [expr {[$::tw tag cget table:1 -lmargin2] == 8 + 5 * [font measure $f 0]}]
    $::v zoom 1.5
    set ok2 [expr {[$::tw tag cget table:1 -lmargin2] == 8 + 5 * [font measure $f 0]}]
    $::v zoom [expr {1 / 1.5}]
    list [expr {"table:1" in $tags}] [$::tw tag cget table -wrap] $ok1 $ok2
} -result {1 word 1 1}

# --- dragscroll ---------------------------------------------------------------
#
# A stand-in widget: a view 100 px high over 1000 px of content, recording
# where it is. dragscroll needs only xview/yview from a widget.

proc fakeview {args} {
    lassign $args axis op n units
    if {$axis eq "xview"} { return {0.0 1.0} }
    if {$op eq "scroll"} {
        set ::fake_y [expr {max(0, min(900, $::fake_y + $n))}]
    }
    list [expr {$::fake_y / 1000.0}] [expr {($::fake_y + 100) / 1000.0}]
}

proc fake_drag {from to {steps 4} {dt 10}} {
    set ::fake_y 500
    dragscroll::press fakeview 10 $from 0
    for {set k 1} {$k <= $steps} {incr k} {
        dragscroll::motion fakeview 10 [expr {$from + ($to - $from) * $k / $steps}] \
            [expr {$k * $dt}]
    }
}

test drag-1 {a small movement is still a tap: no scrolling} -body {
    fake_drag 100 95 1
    set r [list $::fake_y [dragscroll::dragging fakeview]]
    dragscroll::release fakeview 20
    list {*}$r [info exists dragscroll::state(fakeview)]
} -result {500 0 0}

test drag-2 {the content follows the finger: dragging up moves the view down} -body {
    fake_drag 100 40
    set down $::fake_y
    dragscroll::stop fakeview
    fake_drag 40 100
    set up $::fake_y
    dragscroll::stop fakeview
    list $down $up
} -result {560 440}

test drag-3 {a slow release stops dead} -body {
    fake_drag 100 40 4 100
    dragscroll::release fakeview 500
    list $::fake_y [info exists dragscroll::state(fakeview)]
} -result {560 0}

test drag-4 {a flick coasts on in the same direction, slowing to a stop} -body {
    fake_drag 100 40
    dragscroll::release fakeview 45
    set coasting [info exists dragscroll::state(fakeview)]
    set ::waited 0
    after 3000 {set ::waited 1}
    while {!$::waited && [info exists dragscroll::state(fakeview)]} {
        after 50 {set ::tick 1}
        vwait ::tick
    }
    list $coasting [expr {$::fake_y > 560}] [info exists dragscroll::state(fakeview)]
} -result {1 1 0}

test drag-5 {a flick stops at the end of the content} -body {
    fake_drag 100 40
    set ::fake_y 890
    dragscroll::release fakeview 45
    set ::waited 0
    after 1000 {set ::waited 1}
    vwait ::waited
    list $::fake_y [info exists dragscroll::state(fakeview)]
} -result {900 0}

test drag-6 {a press stops a flick} -body {
    fake_drag 100 40
    dragscroll::release fakeview 45
    dragscroll::press fakeview 10 10
    set y $::fake_y
    after 100 {set ::waited 1}
    vwait ::waited
    set r [list [expr {$::fake_y == $y}] [dragscroll::dragging fakeview]]
    dragscroll::release fakeview
    set r
} -result {1 0}

test drag-7 {attach: auto is off off a touch screen; on goes before the class bindings} -constraints tk -body {
    set t [text .t3]
    set r [list [dragscroll::touch] [dragscroll::attach $t] [bindtags $t]]
    lappend r [dragscroll::attach $t 1] [bindtags $t]
    lappend r [dragscroll::attach $t 0] [bindtags $t]
    destroy $t
    set r
} -result {0 0 {.t3 Text . all} 1 {.t3 DragScroll Text . all} 0 {.t3 Text . all}}

test drag-8 {the viewer takes -dragscroll} -constraints tk -body {
    set v2 [mdview::Viewer new [text .t4] -dragscroll 1]
    set r [dragscroll::attached .t4]
    $v2 destroy
    destroy .t4
    list $r [dragscroll::attached $::tw]
} -result {1 0}

proc link_tag {text} {
    foreach t [$::tw tag names] {
        if {[string match l:* $t] && [$::tw get {*}[$::tw tag ranges $t]] eq $text} {
            return $t
        }
    }
}

test drag-9 {a link acts on release, after a tap} -constraints tk -body {
    all
    $::v fold [vh Functions] 1
    $::v press_link [link_tag {the logs}] 10 10
    set before [$::v folded [vh Functions]]
    $::v release
    list $before [$::v folded [vh Functions]]
} -result {1 0}

test drag-10 {a drag that starts on a link does not follow it} -constraints tk -body {
    all
    $::v fold [vh Functions] 1
    $::v press_link [link_tag {the logs}] 10 10
    $::v motion 10 30
    $::v release
    list [$::v folded [vh Functions]] [$::v pressing]
} -result {1 0}

test drag-11 {links: one tap binding set each, the command kept by the viewer} -constraints tk -body {
    all
    set t [link_tag {the logs}]
    list [lsort [$::tw tag bind $t]] [lrange [$::v link_command $t] 1 end]
} -result {{<B1-Motion> <Button-1> <ButtonRelease-1>} {goto logs}}

cleanupTests
