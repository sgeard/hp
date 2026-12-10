# kate: syntax Tcl/Tk;
# mdview: a structured-document viewer for a Tk text widget, with a Markdown
# reader as one way of making the documents. Nothing here knows what the
# documents are about; the hp manual (hp_manual.tcl) is one client.
#
#   mdview          the document model and its heading structure. Pure Tcl.
#   md              Markdown (a GitHub-compatible subset) -> a document.
#                   Pure Tcl.
#   mdview::Viewer  renders a document, or any part of it, into a text widget
#                   the client owns: named styles, folding headings, links,
#                   search and zoom. Needs Tk.
#
# --- the document model --------------------------------------------------------
#
# A document is a dict:
#   title    plain text
#   blocks   a list of blocks, each a list {type ...}:
#     h       level runs names anchor keys   a heading; names are the client's
#                                       labels for it ({} for none), anchor
#                                       the link target it answers to
#     p       runs ?style?              a paragraph
#     pre     lines ?style?             preformatted lines
#     list    items ?style?             a bulleted list; each item is runs
#     table   rows                      header row first; a cell is runs
#     image   name ?style?              a Tk image
#     window  cmd ?style?               an embedded widget: {*}cmd textwidget
#                                       makes it and returns its path
# Runs are a list of {styles text ?target?}: styles is a list of style names
# (empty for body text); a run with a target is a link to that target.
#
# A heading's section is the blocks up to the next heading of the same or a
# higher level. Headings below level 1 fold in the viewer.

package require TclOO
package provide mdview 1.0
source [file join [file dirname [info script]] dragscroll.tcl]

namespace eval mdview {

    # --- runs ---------------------------------------------------------------

    # The plain text of runs
    proc text {runs} {
        set out {}
        foreach run $runs { append out [lindex $run 1] }
        return $out
    }

    # --- the heading structure ------------------------------------------------

    proc headings {doc} {
        set r {}
        set i 0
        foreach b [dict get $doc blocks] {
            if {[lindex $b 0] eq {h}} { lappend r $i }
            incr i
        }
        return $r
    }

    proc block {doc i} {
        return [lindex [dict get $doc blocks] $i]
    }

    # The plain text of heading i
    proc heading_text {doc i} {
        return [text [lindex [block $doc $i] 2]]
    }

    # Index one past the last block of heading i's section
    proc section_end {doc i} {
        set level [lindex [block $doc $i] 1]
        set n [llength [dict get $doc blocks]]
        for {set j [expr {$i + 1}]} {$j < $n} {incr j} {
            set b [block $doc $j]
            if {[lindex $b 0] eq {h} && [lindex $b 1] <= $level} { return $j }
        }
        return $n
    }

    # Heading i and the headings at its level inside the same enclosing
    # section (named or not), in order
    proc peers {doc i} {
        set level [lindex [block $doc $i] 1]
        set from 0
        set to [llength [dict get $doc blocks]]
        for {set j [expr {$i - 1}]} {$j >= 0} {incr j -1} {
            set b [block $doc $j]
            if {[lindex $b 0] eq {h} && [lindex $b 1] < $level} {
                set from $j
                set to [section_end $doc $j]
                break
            }
        }
        lmap h [headings $doc] {
            if {$h < $from || $h >= $to || [lindex [block $doc $h] 1] != $level} continue
            set h
        }
    }

    # The heading whose anchor is a, or {}
    proc find_anchor {doc a} {
        foreach i [headings $doc] {
            if {[lindex [block $doc $i] 4] eq $a} { return $i }
        }
        return {}
    }

    # --- named headings: a topic tree -------------------------------------------
    #
    # Headings with names form a tree from level 2 down (level 1 is the
    # title). A topic path joins one name per level with '-'; looking one up
    # accepts any of a heading's names, or an unambiguous prefix of one.

    # Named headings one level below heading `parent` and inside its section;
    # parent {} means the top: the named level-2 headings.
    proc children {doc parent} {
        if {$parent eq {}} {
            set level 1
            set from 0
            set to [llength [dict get $doc blocks]]
        } else {
            set level [lindex [block $doc $parent] 1]
            set from [expr {$parent + 1}]
            set to [section_end $doc $parent]
        }
        set r {}
        foreach i [headings $doc] {
            if {$i < $from || $i >= $to} continue
            lassign [block $doc $i] - l - names
            if {$l == $level + 1 && $names ne {}} { lappend r $i }
        }
        return $r
    }

    # The named heading that contains heading i, or {} at the top
    proc parent {doc i} {
        set level [lindex [block $doc $i] 1]
        for {set j [expr {$i - 1}]} {$j >= 0} {incr j -1} {
            set b [block $doc $j]
            if {[lindex $b 0] eq {h} && [lindex $b 1] < $level} {
                if {[lindex $b 1] < 2} { return {} }
                return $j
            }
        }
        return {}
    }

    # The topic path of heading i: first names joined by '-'
    proc path {doc i} {
        set parts {}
        while {$i ne {}} {
            set parts [linsert $parts 0 [lindex [block $doc $i] 3 0]]
            set i [parent $doc $i]
        }
        return [join $parts -]
    }

    # Look up a topic path. Returns a dict:
    #   status  ok | ambiguous | unknown
    #   index   the heading (ok)
    #   part    the part that failed, and parent the heading it was looked
    #           for under ({} = the top)
    #   candidates  headings offered instead: those the part is a prefix of,
    #           or every child when nothing matches
    proc lookup {doc topic} {
        set at {}
        foreach part [split [string tolower $topic] -] {
            set kids [children $doc $at]
            set exact {}
            set prefix {}
            foreach k $kids {
                set names [lindex [block $doc $k] 3]
                if {$part in $names} {
                    lappend exact $k
                } else {
                    foreach name $names {
                        if {[string first $part $name] == 0} {
                            lappend prefix $k
                            break
                        }
                    }
                }
            }
            if {[llength $exact] == 1} {
                set at [lindex $exact 0]
            } elseif {[llength $exact] == 0 && [llength $prefix] == 1} {
                set at [lindex $prefix 0]
            } elseif {[llength $exact] + [llength $prefix] > 1} {
                return [dict create status ambiguous part $part parent $at \
                    candidates [concat $exact $prefix]]
            } else {
                return [dict create status unknown part $part parent $at \
                    candidates $kids]
            }
        }
        if {$at eq {}} {
            return [dict create status unknown part {} parent {} \
                candidates [children $doc {}]]
        }
        return [dict create status ok index $at]
    }

    # --- finding a heading by what was typed ------------------------------------
    #
    # Beside its names a heading may have keys: the client's exact spellings
    # for it (for a manual, the commands the section describes). A key is
    # compared as it stands, case and punctuation included, and is looked
    # for at any depth. In a key '#' stands for any one digit.

    proc keys {doc i} {
        return [lindex [block $doc $i] 5]
    }

    # Whether key answers to text; nocase 1 to ignore case
    proc key_matches {key text {nocase 0}} {
        if {[string first # $key] < 0} {
            if {$nocase} {
                return [expr {[string tolower $key] eq [string tolower $text]}]
            }
            return [expr {$key eq $text}]
        }
        regsub -all {[^[:alnum:]_#]} $key {\\&} re
        set re ^[string map {# {[0-9]}} $re]\$
        if {$nocase} { return [regexp -nocase -- $re $text] }
        return [regexp -- $re $text]
    }

    # The headings with a key that is text: as typed, or failing that in
    # any case
    proc find_key {doc text} {
        foreach nocase {0 1} {
            set r {}
            foreach i [headings $doc] {
                foreach k [keys $doc $i] {
                    if {[key_matches $k $text $nocase]} {
                        lappend r $i
                        break
                    }
                }
            }
            if {$r ne {}} break
        }
        return $r
    }

    # The headings, at any depth, one of whose names is text
    proc find_name {doc text} {
        set text [string tolower $text]
        set r {}
        foreach i [headings $doc] {
            if {$text in [lindex [block $doc $i] 3]} { lappend r $i }
        }
        return $r
    }

    # The headings with a name or a key that starts with text
    proc find_prefix {doc text} {
        set text [string tolower $text]
        set r {}
        foreach i [headings $doc] {
            lassign [block $doc $i] - - - names - keys
            foreach n [concat $names $keys] {
                if {[string first $text [string tolower $n]] == 0} {
                    lappend r $i
                    break
                }
            }
        }
        return $r
    }

    # The plain text of a block, as a list of lines
    proc block_lines {b} {
        switch -- [lindex $b 0] {
            h       { return [list [text [lindex $b 2]]] }
            p       { return [list [text [lindex $b 1]]] }
            pre     { return [lindex $b 1] }
            list    { return [lmap item [lindex $b 1] {text $item}] }
            table   {
                return [lmap row [lindex $b 1] {
                    join [lmap cell $row {text $cell}] {  }
                }]
            }
            default { return {} }
        }
    }

    # A line cut to about width characters round position at
    proc excerpt {line at {width 72}} {
        set n [string length $line]
        if {$n <= $width} { return $line }
        set from [expr {max(0, min($at - $width/3, $n - $width))}]
        if {$from > 0} {
            # start at a word, if one starts before the position
            set sp [string first { } $line $from]
            if {$sp >= 0 && $sp < $at} { set from [expr {$sp + 1}] }
        }
        set to [expr {$from + $width - 1}]
        set s [string trim [string range $line $from $to]]
        if {$from > 0} { set s \u2026$s }
        if {$to < $n - 1} { append s \u2026 }
        return $s
    }

    # Search the text for words (every one must be there, in any case, as
    # part of a word or a whole one). The text is taken a named heading at
    # a time: the heading and what follows it up to the next named heading.
    # Returns a list of {heading line}, line being a line of that text
    # with the first word in it; headings whose own text or names have
    # every word come first, the rest in the order of the document.
    proc search {doc words} {
        set words [regexp -all -inline {\S+} [string tolower $words]]
        if {$words eq {}} { return {} }
        set first [lindex $words 0]
        set owner {}
        set sections {}
        set i 0
        foreach b [dict get $doc blocks] {
            if {[lindex $b 0] eq {h} && [lindex $b 3] ne {}} {
                set owner $i
                dict set sections $owner {}
            }
            if {$owner ne {}} {
                dict lappend sections $owner {*}[block_lines $b]
            }
            incr i
        }
        set top {}
        set rest {}
        dict for {h lines} $sections {
            set all [string tolower [join $lines \n]]
            set found 1
            foreach w $words {
                if {[string first $w $all] < 0} { set found 0; break }
            }
            if {!$found} continue
            # the line to show: the first after the heading with the first
            # word, or the heading itself
            set shown [lindex $lines 0]
            set at 0
            foreach line [lrange $lines 1 end] {
                set k [string first $first [string tolower $line]]
                if {$k >= 0} {
                    set shown $line
                    set at $k
                    break
                }
            }
            set title [string tolower "[lindex $lines 0] [lindex [block $doc $h] 3]"]
            set in_title 1
            foreach w $words {
                if {[string first $w $title] < 0} { set in_title 0; break }
            }
            set hit [list $h [excerpt [string trim $shown] $at]]
            if {$in_title} { lappend top $hit } else { lappend rest $hit }
        }
        return [concat $top $rest]
    }

    # Find the heading meant by text, however it was put. In order: a key;
    # a name at any depth (one at the top level is preferred to the same
    # name lower down); a topic path, as lookup; the start of a name or a
    # key; and last a search of the text. Returns a dict:
    #   status   ok        index: the heading
    #            several   candidates: the headings it could be
    #            path      a path that failed below its first part: the
    #                      result of lookup is in `lookup`
    #            found     hits: the result of search
    #            unknown   nothing has it
    proc resolve {doc text} {
        set text [string trim $text]
        if {$text eq {}} { return [dict create status unknown] }
        foreach finder {find_key find_name} {
            set c [$finder $doc $text]
            if {$finder eq {find_name} && [llength $c] > 1} {
                set at_top [lmap i $c {
                    if {[lindex [block $doc $i] 1] != 2} continue
                    set i
                }]
                if {[llength $at_top] == 1} { set c $at_top }
            }
            if {[llength $c] == 1} {
                return [dict create status ok index [lindex $c 0]]
            } elseif {[llength $c] > 1} {
                return [dict create status several candidates $c]
            }
        }
        if {![regexp {\s} $text]} {
            set r [lookup $doc $text]
            if {[dict get $r status] eq {ok}} {
                return [dict create status ok index [dict get $r index]]
            } elseif {[dict get $r parent] ne {}} {
                return [dict create status path lookup $r]
            }
            set c [find_prefix $doc $text]
            if {[llength $c] == 1} {
                return [dict create status ok index [lindex $c 0]]
            } elseif {[llength $c] > 1} {
                return [dict create status several candidates $c]
            }
        }
        set hits [search $doc $text]
        if {$hits ne {}} {
            return [dict create status found hits $hits]
        }
        return [dict create status unknown]
    }

    # Previous / next named heading at the same level under the same parent
    proc sibling {doc i step} {
        set sibs [children $doc [parent $doc $i]]
        set k [lsearch -exact $sibs $i]
        if {$k < 0} { return {} }
        return [lindex $sibs [expr {$k + $step}]]
    }
}

# --- Markdown -----------------------------------------------------------------
#
# The subset: '#' headings (each may be followed by <!-- names: a b ... -->,
# invisible on GitHub, which gives it names; 'topics:' is accepted for
# 'names:'; <!-- keys: ... --> or 'commands:' gives it keys, see
# mdview::find_key), paragraphs, '-' / '*' lists (no nesting), ``` code blocks,
# '|' tables, and inline **bold**, *italic*, `code` and [text](#anchor).
# Headings answer to GitHub's anchors, so links work there too.

namespace eval md {

    proc parse {text} {
        set blocks {}
        set title {}
        set para {}
        set items {}
        set rows {}
        set code {}
        set in_code 0

        foreach line [split [string map {"\r" {}} $text] \n] {
            if {$in_code} {
                if {[regexp {^```} $line]} {
                    lappend blocks [list pre $code]
                    set code {}
                    set in_code 0
                } else {
                    lappend code $line
                }
                continue
            }
            # Anything but a continuation line ends an open paragraph/list/table
            set is_item  [regexp {^\s*[-*] (.*)$} $line -> item]
            set is_row   [regexp {^\s*\|(.*)\|\s*$} $line -> row]
            set is_blank [regexp {^\s*$} $line]
            set is_head  [regexp {^(#{1,6})\s+(.*?)\s*$} $line -> hashes htext]
            set is_fence [regexp {^```} $line]
            set is_names [regexp {^\s*<!--\s*(?:names|topics):(.*?)-->\s*$} $line -> names]
            set is_keys  [regexp {^\s*<!--\s*(?:keys|commands):(.*?)-->\s*$} $line -> keys]
            if {$is_keys} { set is_names 1 }

            if {$para ne {} && ($is_blank || $is_head || $is_fence || $is_item || $is_row || $is_names)} {
                lappend blocks [list p [inline $para]]
                set para {}
            }
            if {$items ne {} && !$is_item} {
                if {!$is_blank && !$is_head && !$is_fence && !$is_row && !$is_names} {
                    # a continuation of the last item
                    lset items end "[lindex $items end] [string trim $line]"
                    continue
                }
                lappend blocks [list list [lmap t $items {inline $t}]]
                set items {}
            }
            if {$rows ne {} && !$is_row} {
                lappend blocks [list table $rows]
                set rows {}
            }

            if {$is_fence} {
                set in_code 1
            } elseif {$is_names} {
                # names and keys belong to the heading just before
                set last [lindex $blocks end]
                if {[lindex $last 0] eq {h}} {
                    if {$is_keys} {
                        lset blocks end 5 [concat [lindex $last 5] \
                            [regexp -all -inline {\S+} $keys]]
                    } else {
                        lset blocks end 3 [concat [lindex $last 3] $names]
                    }
                }
            } elseif {$is_head} {
                set level [string length $hashes]
                set runs [inline $htext]
                if {$level == 1 && $title eq {}} {
                    set title [mdview::text $runs]
                }
                lappend blocks [list h $level $runs {} [anchor $htext] {}]
            } elseif {$is_item} {
                lappend items [string trim $item]
            } elseif {$is_row} {
                # the |---|---| separator row carries no content
                if {![regexp {^[\s|:-]*$} $row]} {
                    lappend rows [lmap c [split_row $row] {inline [string trim $c]}]
                }
            } elseif {!$is_blank} {
                set para [expr {$para eq {} ? [string trim $line] : "$para [string trim $line]"}]
            }
        }
        if {$para ne {}}  { lappend blocks [list p [inline $para]] }
        if {$items ne {}} { lappend blocks [list list [lmap t $items {inline $t}]] }
        if {$rows ne {}}  { lappend blocks [list table $rows] }
        if {$in_code}     { lappend blocks [list pre $code] }
        return [dict create blocks $blocks title $title]
    }

    # Split a table row on '|', except inside `code` (where \| is a literal |)
    proc split_row {row} {
        set cells {}
        set cell {}
        set in_code 0
        set n [string length $row]
        for {set i 0} {$i < $n} {incr i} {
            set c [string index $row $i]
            if {$c eq "\\" && [string index $row $i+1] eq "|"} {
                append cell |
                incr i
            } elseif {$c eq "`"} {
                set in_code [expr {!$in_code}]
                append cell $c
            } elseif {$c eq "|" && !$in_code} {
                lappend cells $cell
                set cell {}
            } else {
                append cell $c
            }
        }
        lappend cells $cell
        return $cells
    }

    # GitHub's heading anchor: lower case, punctuation dropped, spaces to '-'
    proc anchor {text} {
        set s [string tolower [mdview::text [inline $text]]]
        regsub -all {[^[:alnum:] _-]} $s {} s
        return [string map {{ } -} $s]
    }

    # Inline markup -> runs: **bold**, *italic*, `code`, [text](#anchor)
    proc inline {text} {
        set runs {}
        set re {\*\*(.+?)\*\*|`([^`]+)`|\[([^\]]+)\]\(#([^)]+)\)|\*([^*\s][^*]*?)\*}
        while {[regexp -indices $re $text all b c lt la i]} {
            lassign $all s e
            if {$s > 0} {
                lappend runs [list {} [string range $text 0 $s-1]]
            }
            if {[lindex $b 0] >= 0} {
                lappend runs [list bold [string range $text {*}$b]]
            } elseif {[lindex $c 0] >= 0} {
                lappend runs [list code [string range $text {*}$c]]
            } elseif {[lindex $lt 0] >= 0} {
                lappend runs [list {} [string range $text {*}$lt] [string range $text {*}$la]]
            } else {
                lappend runs [list italic [string range $text {*}$i]]
            }
            set text [string range $text $e+1 end]
        }
        if {$text ne {}} {
            lappend runs [list {} $text]
        }
        return $runs
    }
}

# --- the viewer ---------------------------------------------------------------
#
#   set v [mdview::Viewer new $textwidget ?option value ...?]
#     -onlink cmd        a link was clicked: {*}cmd target. Default: go to
#                        the heading with that anchor.
#     -headingextra cmd  {*}cmd viewer index, while heading index's line is
#                        being written: whatever it puts goes on that line.
#     -longpress ms      how long a press on a heading is a long press (500)
#     -dragscroll on     drag the text to scroll it (dragscroll.tcl): auto
#                        (the default: on a touch screen only), 1 or 0.
#                        Links and headings act on release, and not after
#                        a drag, so a drag may start anywhere.
#
# Styles are named sets of text-tag options; -font is given relative to Tk's
# default fonts, as a dict: base (TkDefaultFont or TkFixedFont), scale, and
# any font option (-weight bold, -family ...). Sizes follow the zoom. When a
# run has several styles with fonts, their fonts merge in the order the
# styles were defined, so **bold** in a heading stays heading-sized.
#
# Building a view: clear, then render and/or put/link, then done (which
# makes the widget read-only again and goes to the top).
#
# Folding: Button-1 on a heading folds or unfolds its section; a long press
# or Button-3 does that to the heading and every heading at its level in the
# same enclosing section. A heading folds when its whole section is in the
# rendered range.

namespace eval mdview {
    variable nviewer 0
}

oo::class create mdview::Viewer {
    variable tw opts styles order fonts zoom nlink links tables context press doc prefix

    constructor {textwidget args} {
        set tw $textwidget
        set opts [dict create -onlink {} -headingextra {} -longpress 500 \
            -dragscroll auto]
        foreach {k v} $args {
            if {![dict exists $opts $k]} {
                error "mdview::Viewer: unknown option $k"
            }
            dict set opts $k $v
        }
        set styles [dict create]
        set fonts [dict create]
        set order {}
        set zoom 1.0
        set nlink 0
        set links [dict create]
        set tables [dict create]
        set context {}
        set press {}
        set doc [dict create title {} blocks {}]
        set prefix mdview[incr ::mdview::nviewer]

        dict set fonts ${prefix}_body {}
        my RefreshFonts
        $tw configure -font ${prefix}_body

        # Writer's Title and Heading 1-3 for levels 1-4: size, space above
        # and below
        my style h1 -font {scale 1.8 -weight bold} -justify center \
            -spacing1 4p -spacing3 8p
        my style h2 -font {scale 1.3 -weight bold}  -spacing1 12p -spacing3 6p
        my style h3 -font {scale 1.15 -weight bold} -spacing1 10p -spacing3 6p
        my style h4 -font {-weight bold}            -spacing1 7p  -spacing3 4p
        my style bold   -font {-weight bold}
        my style italic -font {-slant italic}
        my style code   -font {base TkFixedFont} -background #eeeeee
        my style pre    -font {base TkFixedFont} -background #f2f2f2 -wrap none \
            -lmargin1 16 -lmargin2 16 -spacing1 0 -spacing3 0
        my style item   -lmargin1 12 -lmargin2 28
        my style table  -font {base TkFixedFont} -wrap word -lmargin1 8 -lmargin2 8 \
            -spacing1 0 -spacing3 0
        my style thead  -underline 1
        my style link   -foreground #1a5fb4 -underline 1
        my style found  -background #ffe066
        $tw tag bind link <Enter> [list $tw configure -cursor hand2]
        $tw tag bind link <Leave> [list $tw configure -cursor {}]
        dragscroll::attach $tw [dict get $opts -dragscroll]
    }

    destructor {
        my CancelPress
        foreach f [dict keys $fonts] {
            catch {font delete $f}
        }
    }

    method widget {} { return $tw }

    # The document rendered from; with an argument, set it
    method document {args} {
        if {[llength $args]} { set doc [lindex $args 0] }
        return $doc
    }

    # --- styles and fonts -------------------------------------------------------

    # style name: its options. style name option value ...: set them (merged
    # with those it has).
    method style {name args} {
        if {![llength $args]} {
            return [expr {[dict exists $styles $name] ? [dict get $styles $name] : {}}]
        }
        if {![dict exists $styles $name]} { lappend order $name }
        set o [expr {[dict exists $styles $name] ? [dict get $styles $name] : {}}]
        set o [dict merge $o $args]
        dict set styles $name $o
        set topts [dict remove $o -font]
        if {[dict exists $o -font]} {
            set f ${prefix}_s_$name
            dict set fonts $f [dict get $o -font]
            my RefreshFonts
            lappend topts -font $f
        }
        if {[llength $topts]} { $tw tag configure $name {*}$topts }
        # merged fonts stay above every style
        foreach t [$tw tag names] {
            if {[string match font:* $t]} { $tw tag raise $t }
        }
        return $o
    }

    # zoom: the text size factor. zoom factor: multiply it (0.6 to 3.0).
    method zoom {{factor {}}} {
        if {$factor ne {}} {
            set zoom [expr {min(3.0, max(0.6, $zoom*$factor))}]
            my RefreshFonts
            my Hang
        }
        return $zoom
    }

    # The fonts of the styles, the body and the merges, all from their specs
    method RefreshFonts {} {
        dict for {name spec} $fonts {
            set base TkDefaultFont
            set scale 1.0
            set fopts {}
            dict for {k v} $spec {
                switch -- $k {
                    base    { set base $v }
                    scale   { set scale $v }
                    default { lappend fopts $k $v }
                }
            }
            # sizes may be in points (positive) or pixels (negative)
            set size [font actual $base -size]
            set s [expr {max(1, round(abs($size)*$scale*$zoom))}]
            lappend fopts -size [expr {$size < 0 ? -$s : $s}]
            if {$name in [font names]} {
                font configure $name {*}$fopts
            } else {
                font create $name {*}[font actual $base] {*}$fopts
            }
        }
    }

    # The tags for a list of style names (and plain tags), with a merged-font
    # tag when more than one of them has a font
    method Tags {names} {
        set with {}
        foreach s $order {
            if {$s in $names && [dict exists $styles $s -font]} { lappend with $s }
        }
        if {[llength $with] < 2} { return $names }
        set t font:[join $with +]
        if {$t ni [$tw tag names]} {
            set spec {}
            foreach s $with { set spec [dict merge $spec [dict get $styles $s -font]] }
            set f ${prefix}_m_[join $with +]
            dict set fonts $f $spec
            my RefreshFonts
            $tw tag configure $t -font $f
            $tw tag raise $t
        }
        return [concat $names [list $t]]
    }

    # --- building a view ------------------------------------------------------

    method clear {} {
        my CancelPress
        $tw configure -state normal
        $tw delete 1.0 end
        foreach t [$tw tag names] {
            if {([string match {[lf]*:*} $t] && ![string match font:* $t])
                    || [string match table:* $t]} {
                $tw tag delete $t
            }
        }
        foreach m [$tw mark names] {
            if {[string match h:* $m]} { $tw mark unset $m }
        }
        set nlink 0
        set links [dict create]
        set tables [dict create]
        set context {}
    }

    method done {} {
        $tw configure -state disabled
        $tw yview moveto 0
        $tw mark set insert 1.0
    }

    # Text in the given styles
    method put {text args} {
        $tw insert end $text [my Tags [concat $args $context]]
    }

    # A link: cmd is run (at global level) when the text is tapped: on
    # release, and not if the press became a drag
    method link {text cmd args} {
        set t l:[incr nlink]
        $tw insert end $text [my Tags [concat link $t $args $context]]
        dict set links $t $cmd
        $tw tag bind $t <ButtonPress-1>   [list [self] press_link $t %x %y]
        $tw tag bind $t <B1-Motion>       [list [self] motion %x %y]
        $tw tag bind $t <ButtonRelease-1> [list [self] release]
    }

    # The command of link tag t
    method link_command {t} {
        return [dict get $links $t]
    }

    # Runs in their styles, plus outer styles
    method runs {runs args} {
        foreach run $runs {
            lassign $run rs text target
            if {[llength $run] > 2} {
                my link $text [my LinkCmd $target] {*}$rs {*}$args
            } else {
                my put $text {*}$rs {*}$args
            }
        }
    }

    method LinkCmd {target} {
        set cmd [dict get $opts -onlink]
        if {$cmd eq {}} { return [list [self] goto $target] }
        return [list {*}$cmd $target]
    }

    # Render blocks [from, to) of the document. A heading below level 1
    # whose whole section is in the range folds: its line is tagged fh:i,
    # the rest of its section fb:i, and its marker is two glyphs, fo:i (open)
    # and fs:i (shut), one of them always elided.
    method render {from to} {
        set blocks [dict get $doc blocks]
        set folds {}
        for {set i $from} {$i < $to} {incr i} {
            set at($i) [$tw index end-1c]
            set b [lindex $blocks $i]
            switch -- [lindex $b 0] {
                h {
                    lassign $b - level runs
                    $tw mark set h:$i end-1c
                    $tw mark gravity h:$i left
                    set context [list h[expr {min($level, 4)}] fh:$i]
                    set end [mdview::section_end $doc $i]
                    if {$level > 1 && $end <= $to} {
                        lappend folds $i $end
                        my put "\u25be " fo:$i
                        my put "\u25b8 " fs:$i
                        $tw tag configure fs:$i -elide 1
                    }
                    my runs $runs
                    set extra [dict get $opts -headingextra]
                    if {$extra ne {}} { {*}$extra [self] $i }
                    my put \n
                    set context {}
                }
                p {
                    my runs [lindex $b 1] {*}[lindex $b 2]
                    my put \n\n
                }
                pre {
                    set style [expr {[llength $b] > 2 ? [lindex $b 2] : {pre}}]
                    my put "[join [lindex $b 1] \n]\n" {*}$style
                    my put \n
                }
                list {
                    set style [expr {[llength $b] > 2 ? [lindex $b 2] : {item}}]
                    foreach item [lindex $b 1] {
                        my put "\u2022 " {*}$style
                        my runs $item {*}$style
                        my put \n {*}$style
                    }
                    my put \n
                }
                table {
                    my Table [lindex $b 1]
                }
                image {
                    set e [$tw index end-1c]
                    $tw image create $e -image [lindex $b 1]
                    foreach t [my Tags [lindex $b 2]] { $tw tag add $t $e }
                    my put \n\n
                }
                window {
                    set e [$tw index end-1c]
                    $tw window create $e -create [list {*}[lindex $b 1] $tw]
                    foreach t [my Tags [lindex $b 2]] { $tw tag add $t $e }
                    my put \n\n
                }
            }
        }
        set at($to) [$tw index end-1c]
        foreach {i end} $folds {
            $tw tag add fb:$i $at([expr {$i + 1}]) $at($end)
            my BindHeading $i
        }
    }

    # A table as fixed-width text, columns padded to line up
    # A table is padded out in the table style's (fixed-width) font. A row
    # too long for the window wraps, and the wrapped part lines up with the
    # start of the last column: each table has a tag table:n whose -lmargin2
    # is that column's offset, recomputed when the zoom changes (Hang).
    method Table {rows} {
        set ncol [tcl::mathfunc::max {*}[lmap r $rows {llength $r}]]
        set widths [lrepeat $ncol 0]
        foreach r $rows {
            set k 0
            foreach c $r {
                set n [string length [mdview::text $c]]
                lset widths $k [expr {max([lindex $widths $k], $n)}]
                incr k
            }
        }
        set t table:[expr {[dict size $tables] + 1}]
        dict set tables $t [expr {[tcl::mathop::+ 0 {*}[lrange $widths 0 end-1]]
                                  + 2 * ($ncol - 1)}]
        my Hang $t
        set head 1
        foreach r $rows {
            set row [expr {$head ? [list table thead $t] : [list table $t]}]
            set k 0
            foreach c $r {
                my runs $c {*}$row
                if {$k < [llength $r] - 1} {
                    set pad [expr {[lindex $widths $k] + 2 - [string length [mdview::text $c]]}]
                    my put [string repeat " " $pad] {*}$row
                }
                incr k
            }
            my put \n table $t
            set head 0
        }
        my put \n
    }

    # Set the hanging indent of the given table tags (all by default)
    method Hang {args} {
        if {![llength $args]} { set args [dict keys $tables] }
        set o [my style table]
        set left [expr {[dict exists $o -lmargin1] ? [winfo pixels $tw [dict get $o -lmargin1]] : 0}]
        set f [$tw tag cget table -font]
        if {$f eq {}} { set f [$tw cget -font] }
        set w [font measure $f 0]
        foreach t $args {
            $tw tag configure $t -lmargin2 [expr {$left + $w * [dict get $tables $t]}]
        }
    }

    # --- folding ----------------------------------------------------------------
    #
    # Folding sets -elide on fb:i; unfolding unsets it rather than setting 0,
    # so a folded section hides everything inside it whatever the state of
    # the sections within.

    method BindHeading {i} {
        $tw tag bind fh:$i <ButtonPress-1>   [list [self] press $i %x %y]
        $tw tag bind fh:$i <B1-Motion>       [list [self] motion %x %y]
        $tw tag bind fh:$i <ButtonRelease-1> [list [self] release]
        $tw tag bind fh:$i <Button-3>        [list [self] fold_peers $i]
        $tw tag bind fh:$i <Enter> [list $tw configure -cursor hand2]
        $tw tag bind fh:$i <Leave> [list $tw configure -cursor {}]
    }

    method foldable {i} {
        return [expr {[$tw tag ranges fb:$i] ne {}}]
    }

    method folded {i} {
        return [expr {[my foldable $i] && [$tw tag cget fb:$i -elide] ne {}}]
    }

    # Fold (shut 1) or unfold (shut 0) heading i's section
    method fold {i shut} {
        if {![my foldable $i]} return
        set on  [expr {$shut ? 1 : {}}]
        set off [expr {$shut ? {} : 1}]
        $tw tag configure fb:$i -elide $on
        $tw tag configure fo:$i -elide $on
        $tw tag configure fs:$i -elide $off
    }

    method toggle {i} {
        my fold $i [expr {![my folded $i]}]
    }

    # Heading i and its peers all take the opposite of i's state
    method fold_peers {i} {
        set shut [expr {![my folded $i]}]
        foreach p [mdview::peers $doc $i] { my fold $p $shut }
    }

    # Fold every heading below `level`, unfold the rest
    method fold_below {level} {
        foreach i [mdview::headings $doc] {
            my fold $i [expr {[lindex [mdview::block $doc $i] 1] > $level}]
        }
    }

    # Button-1 down on heading i: a short press toggles it, a long one folds
    # its peers; dragging (scrolling with a finger) first does neither
    method press {i x y} {
        my Press [list my toggle $i] [list my fold_peers $i] $x $y
    }

    # Button-1 down on link tag t: a tap follows it
    method press_link {t x y} {
        my Press [list uplevel #0 [dict get $links $t]] {} $x $y
    }

    # short and long are scripts for a tap and a long press ({} for none)
    method Press {short long x y} {
        my CancelPress
        set timer [expr {$long eq {} ? {}
            : [after [dict get $opts -longpress] [list [self] long_press]]}]
        set press [dict create short $short long $long x $x y $y \
            done 0 timer $timer]
    }

    method long_press {} {
        if {$press eq {}} return
        dict set press done 1
        {*}[dict get $press long]
    }

    method motion {x y} {
        if {$press eq {}} return
        set far $::dragscroll::threshold
        if {abs($x - [dict get $press x]) > $far || abs($y - [dict get $press y]) > $far} {
            my CancelPress
        }
    }

    # A tap acts on release; a long press has already acted
    method release {} {
        if {$press eq {}} return
        set short [dict get $press short]
        set done [dict get $press done]
        my CancelPress
        if {!$done} { {*}$short }
    }

    method pressing {} { return [expr {$press ne {}}] }

    method CancelPress {} {
        if {$press ne {}} { after cancel [dict get $press timer] }
        set press {}
    }

    # Unfold every section that hides text index idx
    method reveal {idx} {
        foreach t [$tw tag names $idx] {
            if {[string match fb:* $t]} { my fold [string range $t 3 end] 0 }
        }
    }

    # --- moving about -----------------------------------------------------------

    # Show the heading with anchor target, unfolding what hides it; false
    # when it is not in the view
    method goto {target} {
        set i [mdview::find_anchor $doc $target]
        if {$i eq {} || "h:$i" ni [$tw mark names]} { return 0 }
        my reveal h:$i
        $tw yview [$tw index h:$i]
        return 1
    }

    # Highlight every match of pat in the view, folded text included, and
    # move to the next one after the insert mark (wrapping), unfolding what
    # hides it. Returns its index, or {} (and a bell) when there is none.
    method find {pat} {
        $tw tag remove found 1.0 end
        if {$pat eq {}} return
        set from [$tw index insert]
        set first {}
        set idx 1.0
        while {[set idx [$tw search -elide -nocase -count n -- $pat $idx end]] ne {}} {
            $tw tag add found $idx "$idx + $n chars"
            if {$first eq {}} { set first $idx }
            set idx [$tw index "$idx + $n chars"]
        }
        if {$first eq {}} {
            bell
            return
        }
        set next [$tw search -elide -nocase -- $pat "$from + 1 chars" end]
        if {$next eq {}} { set next $first }
        my reveal $next
        $tw mark set insert $next
        $tw see $next
        return $next
    }
}
