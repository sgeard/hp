# kate: syntax Tcl/Tk;
# Checks MANUAL.md: its structure (what the viewer and the ?topic lookup rely
# on) and that every example in it gives the result it states.
#
#   tclsh test_manual.tcl ?command ...?
# The arguments are the command that runs hp, default ./hp (as test_hp.tcl).
#
# Examples are taken from code blocks, in two forms:
#   hp ARGS -> RESULT        one line: hp run with ARGS (shell-style quoting)
#                            must print RESULT as its last line
#   $ hp OPTIONS             a whole block: a terminal session. Lines starting
#   0.000000                 ':: ' are typed input, every other line is the
#   :: 2 3 +                 output expected, in order. hp is run with -np
#   5.000000                 and OPTIONS, the input on stdin.

set dir [file dirname [file normalize [info script]]]
source [file join $dir mdview.tcl]

set hp_cmd [expr {$argc > 0 ? $argv : {./hp}}]
set n_passed 0
set n_failed 0

proc pass {what} {
    incr ::n_passed
}
proc fail {what} {
    incr ::n_failed
    puts "FAIL: $what"
}
proc check {cond what} {
    if {[uplevel 1 [list expr $cond]]} { pass $what } else { fail $what }
}

set f [open [file join $dir MANUAL.md] r]
fconfigure $f -encoding utf-8
set text [read $f]
close $f
set doc [md::parse $text]
set blocks [dict get $doc blocks]

# --- structure --------------------------------------------------------------

check {[dict get $doc title] ne {}} {the manual has a '#' title}

# Every section below the title can be reached by a topic, with valid names
# that are unique among its siblings
set heads [mdview::headings $doc]
foreach i $heads {
    lassign [lindex $blocks $i] - level htext names
    if {$level < 2} continue
    check {$names ne {}} "heading '$htext' has topic names"
    foreach n $names {
        check {[regexp {^[a-z0-9]+$} $n]} "topic name '$n' ($htext) is lower-case letters and digits"
    }
}
foreach parent [concat [list {}] $heads] {
    set seen {}
    foreach k [mdview::children $doc $parent] {
        foreach n [lindex $blocks $k 3] {
            if {[dict exists $seen $n]} {
                fail "topic name '$n' used twice under '[mdview::path $doc $parent]'"
            }
            dict set seen $n 1
        }
    }
}
# Every heading's own path finds it again
foreach i $heads {
    if {[lindex $blocks $i 1] < 2} continue
    set p [mdview::path $doc $i]
    set r [mdview::lookup $doc $p]
    check {[dict get $r status] eq {ok} && [dict get $r index] == $i} "?$p finds its heading"
}

# Links are to headings of the manual, and resolve
foreach b $blocks {
    set cells {}
    switch -- [lindex $b 0] {
        p     { set cells [list [lindex $b 1]] }
        list  { set cells [lindex $b 1] }
        table { set cells [concat {*}[lindex $b 1]] }
    }
    foreach runs $cells {
        foreach run $runs {
            if {[llength $run] > 2} {
                set a [lindex $run 2]
                check {[mdview::find_anchor $doc $a] ne {}} "link #$a resolves"
            }
        }
    }
}

# Nothing outside the subset (code blocks excepted)
set in_code 0
set ln 0
foreach line [split $text \n] {
    incr ln
    if {[regexp {^```} $line]} { set in_code [expr {!$in_code}]; continue }
    if {$in_code} continue
    set code_free [regsub -all {`[^`]*`} $line {}]
    check {![regexp {!\[} $code_free]} "line $ln: no images"
    check {![regexp {\]\((?!#)} $code_free]} "line $ln: links only within the manual"
    check {![regexp {^\s{2,}[-*] } $line]} "line $ln: no nested lists"
    if {![regexp {^\s*<!--\s*topics:.*-->\s*$} $line]} {
        check {![regexp {<[A-Za-z/!]} $code_free]} "line $ln: no HTML"
    }
}

# --- examples ---------------------------------------------------------------

proc run_hp {args} {
    global hp_cmd
    set input {}
    if {[set k [lsearch -exact $args <<]] >= 0} {
        set input [lindex $args $k+1]
        set args [lreplace $args $k $k+1]
    }
    # stderr (the runtime's floating-point exception notes) is not part of
    # what an example shows
    set null [expr {$::tcl_platform(platform) eq {windows} ? {NUL} : {/dev/null}}]
    if {[catch {exec -- {*}$hp_cmd {*}$args << $input 2> $null} out]} {
        return "(exec failed: $out)"
    }
    return [string trimright [string map {"\r" {}} $out] \n]
}

set n_examples 0
foreach b $blocks {
    if {[lindex $b 0] ne {pre}} continue
    set lines [lindex $b 1]
    if {[regexp {^\$ hp(\s.*)?$} [lindex $lines 0] -> opts]} {
        # a terminal session
        incr n_examples
        set inputs {}
        set expected {}
        foreach l [lrange $lines 1 end] {
            if {[regexp {^:: (.*)$} $l -> in]} {
                lappend inputs $in
            } else {
                lappend expected $l
            }
        }
        if {[lindex $inputs end] ni {q quit =}} { lappend inputs q }
        set out [run_hp -np {*}$opts << [join $inputs \n]]
        set exp [join $expected \n]
        if {$out eq $exp} {
            pass session
        } else {
            fail "session '[lindex $lines 0]' [list $inputs]:\n--- got\n$out\n--- expected\n$exp"
        }
        continue
    }
    foreach l $lines {
        if {![regexp {^hp\s+(.*?")\s+->\s+(.*?)\s*$} $l -> hargs want]} continue
        incr n_examples
        set got [lindex [split [run_hp {*}$hargs] \n] end]
        if {$got eq $want} {
            pass $l
        } else {
            fail "$l\n    got '$got'"
        }
    }
}
check {$n_examples > 0} {the manual has examples}

puts "MANUAL.md: $n_examples examples; checks passed: $n_passed  failed: $n_failed"
exit [expr {$n_failed > 0 ? 1 : 0}]
