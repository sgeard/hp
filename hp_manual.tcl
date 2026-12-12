# kate: syntax Tcl/Tk;
# The hp manual viewer, for hp_tk.tcl on the desktop and on AndroWish.
# MANUAL.md is the single source; GitHub renders the same file as the online
# manual. The general machinery (the Markdown reader, rendering, folding,
# search, zoom) is mdview.tcl; this is what is particular to the manual:
# its toolbar, the contents page, ?topic lookup and the navigation bar.
# It knows nothing about hp itself; hp_tk.tcl decides where the viewer lives.
#
# Topics: each heading may be followed by  <!-- topics: name alias ... -->
# and  <!-- commands: spelling ... -->  (both invisible on GitHub). A topic
# path joins names with '-', one per level, from the '##' sections down:
# ?functions-trig-tan. A name alone finds its section at any depth (?tan),
# and so does a command as it is typed (?||, ?fix2); ??words searches the
# text. The order tried is mdview::resolve.

source [file join [file dirname [info script]] mdview.tcl]

namespace eval manual {
    variable doc  {}      ;# the parsed manual
    variable file {}      ;# where it was read from
    variable w            ;# array of widget paths
    variable v  {}        ;# the mdview::Viewer
    variable shown {}     ;# heading index on show, {} for contents/all

    # Read and parse the manual. Returns {} or the error message.
    proc load {path} {
        variable doc
        variable file $path
        if {[catch {
            set f [open $path r]
            fconfigure $f -encoding utf-8
            set text [read $f]
            close $f
        } err]} {
            set doc {}
            return $err
        }
        set doc [md::parse $text]
        return {}
    }

    proc loaded {} {
        variable doc
        return [expr {$doc ne {}}]
    }

    # Build the viewer into frame `parent`. back, if given, is the command for
    # a Back button (used where the viewer replaces the calculator).
    proc create {parent {back {}}} {
        variable w
        variable v

        set bar [ttk::frame $parent.bar]
        if {$back ne {}} {
            set bb [ttk::button $bar.back -text Back -width 5 -command $back]
            pack $bb -side left -padx {0 4}
        }
        set cb [ttk::button $bar.contents -text Contents -command {manual::show ??}]
        set zs [ttk::button $bar.smaller -text A\u2212 -width 3 -command {manual::resize 0.85}]
        set zl [ttk::button $bar.larger  -text A+ -width 3 -command {manual::resize 1.15}]
        pack $cb $zs $zl -side left -padx {0 4}
        set fe [ttk::entry $bar.find -width 12]
        set fb [ttk::button $bar.findb -text Find -width 5 -command manual::find]
        pack $fb -side right
        pack $fe -side right -padx 4 -fill x -expand 1
        bind $fe <Return> manual::find

        set tf [ttk::frame $parent.tf]
        set tw [text $tf.t -wrap word -padx 8 -pady 6 \
            -cursor {} -state disabled -width 60 -height 30 -relief flat \
            -highlightthickness 0 -spacing1 1 -spacing3 1]
        set sb [ttk::scrollbar $tf.sb -orient vertical -command [list $tw yview]]
        $tw configure -yscrollcommand [list $sb set]
        grid $tw -row 0 -column 0 -sticky nsew
        grid $sb -row 0 -column 1 -sticky ns
        grid columnconfigure $tf 0 -weight 1
        grid rowconfigure $tf 0 -weight 1

        pack $bar -side top -fill x -padx 4 -pady 4
        pack $tf -side top -fill both -expand 1

        array set w [list text $tw find $fe]
        set v [mdview::Viewer new $tw -onlink manual::follow \
            -headingextra manual::heading_topic]
        $v zoom 1.3
        $v style topic -font {scale 0.85} -foreground #777777
        $v style nav   -font {scale 0.85}
        $v style note  -foreground #a01010
        return $parent
    }

    # Larger or smaller text, within reason
    proc resize {factor} {
        variable v
        $v zoom $factor
    }

    # A named heading's topic path, small and grey after its text
    proc heading_topic {viewer i} {
        variable doc
        if {[lindex [mdview::block $doc $i] 3] ne {}} {
            $viewer put "  ?[mdview::path $doc $i]" topic
        }
    }

    # A link in the text: to its heading
    proc follow {target} {
        variable doc
        set h [mdview::find_anchor $doc $target]
        if {$h ne {}} { show_heading $h }
    }

    # --- showing ------------------------------------------------------------

    # Show what was asked for, as typed: ?? (or nothing) is the contents,
    # ??words a search of the text, and ?name (or a bare name) a topic: a
    # command, a section's name, a topic path, or the start of one.
    proc show {request} {
        variable doc
        variable shown {}
        set request [string trim $request]
        if {![start]} return
        if {$request in {{} ? ??}} {
            contents
        } elseif {[string range $request 0 1] eq {??}} {
            search_page [string trim [string range $request 2 end]]
        } else {
            if {[string index $request 0] eq {?}} {
                set request [string range $request 1 end]
            }
            topic $request
        }
        finish
    }

    # Show the section of heading i
    proc show_heading {i} {
        variable shown {}
        if {![start]} return
        section $i
        finish
    }

    # The page for ?name
    proc topic {name} {
        variable doc
        variable v
        set r [mdview::resolve $doc $name]
        switch -- [dict get $r status] {
            ok      { section [dict get $r index] }
            several {
                $v put "?$name could mean more than one topic:\n\n" note
                candidates [dict get $r candidates]
            }
            path    { not_found $name [dict get $r lookup] }
            found   {
                $v put "?$name: no topic '$name'. It is mentioned in:\n\n" note
                hits [dict get $r hits]
            }
            default {
                $v put "?$name: nothing in the manual has '$name'. The topics are:\n\n" note
                candidates [mdview::children $doc {}]
            }
        }
    }

    # The page for ??words
    proc search_page {words} {
        variable doc
        variable v
        set found [mdview::search $doc $words]
        if {$found eq {}} {
            $v put "??$words: nothing in the manual has '$words'. The topics are:\n\n" note
            candidates [mdview::children $doc {}]
            return
        }
        set n [llength $found]
        $v put "??$words: [expr {$n == 1 ? {1 section} : "$n sections"}]\n\n" topic
        hits $found
    }

    # A list of headings, each a link with its topic path
    proc candidates {list} {
        variable doc
        variable v
        foreach k $list {
            $v put "    "
            link_to $k ?[mdview::path $doc $k]
            $v put "  [mdview::heading_text $doc $k]\n"
        }
        contents_link
    }

    # The foot of a list of headings: the way back to the contents
    proc contents_link {} {
        variable v
        $v put \n
        $v link Contents {manual::show ??}
        $v put \n
    }

    # The result of a search: each heading a link, with the line found
    proc hits {list} {
        variable doc
        variable v
        foreach hit $list {
            lassign $hit k line
            link_to $k
            $v put "  ?[mdview::path $doc $k]\n" topic
            $v put "    $line\n"
        }
        contents_link
    }

    # The whole manual, as an outline: '###' and '####' folded
    proc show_all {} {
        variable doc
        variable v
        variable shown {}
        if {![start]} return
        $v render 0 [llength [dict get $doc blocks]]
        $v fold_below 2
        finish
    }

    # Clear the view; false (with a message) when there is no manual
    proc start {} {
        variable v
        variable doc
        $v clear
        $v document $doc
        if {[loaded]} { return 1 }
        variable file
        $v put "The manual could not be read ($file)." note
        finish
        return 0
    }

    proc finish {} {
        variable v
        $v done
    }

    proc link_to {i {label {}}} {
        variable doc
        variable v
        if {$label eq {}} { set label [mdview::heading_text $doc $i] }
        $v link $label [list manual::show_heading $i]
    }

    proc contents {} {
        variable doc
        variable v
        $v put "[dict get $doc title]\n" h1
        $v put "Type ?name for a command or a section (?sin, ?||, ?units), or ??words to search the text.\n\n" topic
        set first 1
        foreach i [mdview::children $doc {}] {
            # a blank line between major sections
            if {!$first} { $v put \n }
            set first 0
            $v put "?[mdview::path $doc $i]  " topic
            link_to $i
            $v put \n
            foreach k [mdview::children $doc $i] {
                $v put "    "
                link_to $k
                $v put "  ?[mdview::path $doc $k]\n" topic
            }
        }
        $v put \n
        $v link {The whole manual} manual::show_all
        $v put \n
    }

    proc section {i} {
        variable doc
        variable v
        variable shown $i
        nav $i
        set end [mdview::section_end $doc $i]
        # heading, then its own subsections as links before the text
        $v render $i [expr {$i + 1}]
        set kids [mdview::children $doc $i]
        if {$kids ne {}} {
            $v put "In this section: " nav
            set first 1
            foreach k $kids {
                if {!$first} { $v put ",  " nav }
                link_to $k
                set first 0
            }
            $v put \n\n
        }
        $v render [expr {$i + 1}] $end
    }

    # Contents | Up | Previous | Next
    proc nav {i} {
        variable doc
        variable v
        $v link Contents {manual::show ??} nav
        set up [mdview::parent $doc $i]
        if {$up ne {}} {
            $v put "  |  " nav
            $v link "Up: [mdview::heading_text $doc $up]" \
                [list manual::show_heading $up] nav
        }
        foreach step {-1 1} label {Previous Next} {
            set s [mdview::sibling $doc $i $step]
            if {$s ne {}} {
                $v put "  |  " nav
                $v link "$label: [mdview::heading_text $doc $s]" \
                    [list manual::show_heading $s] nav
            }
        }
        $v put \n
    }

    proc not_found {topic r} {
        variable doc
        variable v
        set part [dict get $r part]
        set under [dict get $r parent]
        set where [expr {$under eq {} ? {} : " under ?[mdview::path $doc $under]"}]
        if {[dict get $r status] eq {ambiguous}} {
            $v put "?$topic: '$part' could mean more than one topic$where:\n\n" note
        } else {
            $v put "?$topic: no topic '$part'$where. The topics there are:\n\n" note
        }
        candidates [dict get $r candidates]
    }

    # The find entry's text, from the last match on
    proc find {} {
        variable w
        variable v
        return [$v find [string trim [$w(find) get]]]
    }
}
