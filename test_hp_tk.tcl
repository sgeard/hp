# Tests for hp_tk.tcl and the manual viewer (hp_manual.tcl). Runs under
# plain tclsh: ::hp_tk_nogui stops hp_tk.tcl starting Tk.
#
#   unit        hp::parse_line fed recorded lines; the callbacks it fires
#               are logged and checked
#   functional  the real ./hp driven through hp::start / hp::send
#   manual      which lines the GUI keeps for the manual; the manual viewer
#               itself on MANUAL.md where Tk can start (constraint tk). The
#               general machinery under it is tested by test_mdview.tcl.

package require tcltest
namespace import tcltest::*

set ::hp_tk_nogui 1
source [file join [file dirname [file normalize [info script]]] hp_tk.tcl]

# HP_EXE names the program to test in place of the hp beside the script
# (`make tktest debug=1` passes ./hp_d)
if {[info exists ::env(HP_EXE)]} {
    rename hp::find_exe hp::find_exe_beside
    proc hp::find_exe {} {
        set found [hp::find_exe_beside]
        expr {[file exists $found] ? $::env(HP_EXE) : $found}
    }
}

# Callback recorder: every event lands in ::events as {event args...}.
proc record {args} { lappend ::events $args }
set cbs [dict create stack {record stack} message {record message} \
    exited {record exited}]
# The same with the program listing, for the tests that are about it
set pcbs [dict replace $cbs program {record program}]

proc feed {lines} {
    set ::events {}
    set hp::regbuf {}
    set hp::listing {}
    set hp::callbacks $::pcbs
    foreach l $lines { hp::parse_line $l }
    return $::events
}

test load-1 {hp_tk.tcl loads drag-to-scroll for the History pane} {
    llength [info commands dragscroll::attach]
} 1

# --- unit: parse_line -------------------------------------------------------

test parse-1 {single x: line is a complete dump} {
    feed {{x: 7}}
} {{stack {{x: 7}}}}

test parse-2 {full dump arrives as one stack event, top-to-bottom} {
    feed {{t: 1} {s: 2} {z: 3} {y: 4} {x: 5}}
} {{stack {{t: 1} {s: 2} {z: 3} {y: 4} {x: 5}}}}

test parse-3 {partial dump fires nothing} {
    feed {{y: 4}}
} {}

test parse-4 {unknown command is an error message} {
    feed {{foo ???}}
} {{message {foo ???} error}}

test parse-5 {underflow with a reason is an error message} {
    feed {{+ ??? needs 2 operands}}
} {{message {+ ??? needs 2 operands} error}}

test parse-5b {an error of a command with its name is an error message} {
    feed {{gto .zz ??? no such label} {at 99 ???} {to foo ??? not a unit}}
} {{message {gto .zz ??? no such label} error} {message {at 99 ???} error} {message {to foo ??? not a unit} error}}

test parse-6 {other text is an info message} {
    feed {{hp version 1.0}}
} {{message {hp version 1.0} info}}

test parse-7 {'???' elsewhere in a line is not an error} {
    feed {{what it is ??? this ???x}}
} {{message {what it is ??? this ???x} info}}

test parse-8 {a message discards a half-read dump} {
    feed {{y: 4} {foo ???} {x: 5}}
} {{message {foo ???} error} {stack {{x: 5}}}}

test parse-9 {blank lines and CR are ignored} {
    feed [list {} "x: 1\r"]
} {{stack {{x: 1}}}}

test parse-10 {dumps are independent} {
    feed {{y: 1} {x: 2} {x: 3}}
} {{stack {{y: 1} {x: 2}}} {stack {{x: 3}}}}

test parse-11 {a unit confirmation is info and leaves the dump intact} {
    feed {{5'11" = 1.803400 m} {x: 1.803400}}
} {{message {5'11" = 1.803400 m} info} {stack {{x: 1.803400}}}}

test parse-12 {a command-form confirmation is info too} {
    feed {{-40 degF = -40 °C} {y: 1} {x: -40}}
} {{message {-40 degF = -40 °C} info} {stack {{y: 1} {x: -40}}}}

test parse-13 {a comma-mode dump is a stack event like any other} {
    feed {{y: 1,500000+2i} {x: 2,500000}}
} {{stack {{y: 1,500000+2i} {x: 2,500000}}}}

test parse-14 {a comma-mode error line is an error} {
    feed {{2.5 ???} {x: 0}}
} {{message {2.5 ???} error} {stack {{x: 0}}}}

test listing-1 {a listing arrives as one program event} {
    feed {{@begin run} {@ 001 lbl .a} {@>002 +} {@end}}
} {{program run {{ 001 lbl .a} {>002 +}}}}

test listing-2 {recording, and an empty program} {
    feed {{@begin rec} {@end} {prgm 000}}
} {{program rec {}} {message {prgm 000} info}}

test listing-3 {a listing does not disturb the dump round it} {
    feed {{y: 1} {@begin run} {@ 001 rtn} {@end} {x: 2}}
} {{program run {{ 001 rtn}}} {stack {{y: 1} {x: 2}}}}

test listing-4 {a line starting with @ outside a listing is a message} {
    feed {{@begin ???} {@end ???} {@x ???}}
} {{message {@begin ???} error} {message {@end ???} error} {message {@x ???} error}}

test listing-5 {a listing cut short is dropped and the line is read as usual} {
    feed {{@begin run} {@ 001 rtn} {foo ???} {@end}}
} {{message {foo ???} error} {message @end info}}

test fire-1 {missing callback is ignored} {
    set hp::callbacks {}
    hp::fire stack {{x: 1}}
} {}

test stack-size-1 {stack size matches the exe} {
    hp::stack_size
} 5

test native-copy-1 {a wrapped exe is copied to a stamped temp directory, once} -setup {
    set src [makeFile {fake exe} hp_fake.exe]
    set saved [array get ::env TEMP]
    set ::env(TEMP) [temporaryDirectory]
} -body {
    set a [hp::native_copy $src]
    set b [hp::native_copy $src]
    list [expr {$a eq $b}] \
        [expr {[file tail [file dirname $a]] eq "hpcalc-[file mtime $src]"}] \
        [viewFile $a]
} -cleanup {
    file delete -force [file dirname $a]
    removeFile hp_fake.exe
    unset ::env(TEMP)
    array set ::env $saved
} -result {1 1 {fake exe}}

# --- functional: drive the real exe -----------------------------------------

testConstraint exe [file executable [hp::find_exe]]

proc wait_for {n} {
    # the timeout writes ::events too, or the vwait on it would never return
    unset -nocomplain ::timeout
    set id [after 5000 {set ::timeout 1; set ::events $::events}]
    while {[llength $::events] < $n && ![info exists ::timeout]} {
        vwait ::events
    }
    after cancel $id
    return $::events
}

test exe-1 {3 4 + then an error then quit} -constraints exe -setup {
    set ::events {}
} -body {
    set err [hp::start $cbs]
    hp::send {3 4 +}
    hp::send foo
    hp::send q
    list $err [wait_for 4]
} -result {{} {{stack {{x: 7}}} {message {foo ???} error} {stack {{x: 7}}} exited}}

test exe-2 {send after exit is a no-op} -constraints exe -body {
    hp::send {1 2 +}
} -result {}

test exe-4 {extra arguments reach the exe: decimal-comma mode} -constraints exe -setup {
    set ::events {}
} -body {
    set err [hp::start $cbs {-comma}]
    hp::send {2,5 2 *}
    hp::send 2.5
    hp::send q
    list $err [wait_for 4]
} -result {{} {{stack {{x: 5}}} {message {2.5 ???} error} {stack {{x: 5}}} exited}}

test exe-5 {several arguments: comma and complex together} -constraints exe -setup {
    set ::events {}
} -body {
    set err [hp::start $cbs {-comma -c}]
    hp::send {(1,5;2)}
    hp::send q
    list $err [wait_for 2]
} -result {{} {{stack {{x: 1,500000+2i}}} exited}}

test exe-6 {the listing follows the recording and the edit pointer} -constraints exe -setup {
    set ::events {}
} -body {
    set err [hp::start $pcbs]
    hp::send {prgm lbl .a 1 +}
    hp::send {at 1}
    hp::send q
    list $err [wait_for 5]
} -result {{} {{program rec {{ 001 lbl .a} { 002 1} {>003 +}}} {message {prgm 003 +} info}\
 {program rec {{>001 lbl .a} { 002 1} { 003 +}}} {message {prgm 001 lbl .a} info} exited}}

test exe-7 {a line sent while a program runs stops it} -constraints exe -setup {
    set ::events {}
} -body {
    set err [hp::start $pcbs]
    hp::send {prgm lbl .a 1 + gto .a prgm}
    wait_for 1
    set ::events {}
    hp::send {0 .a}
    after 300 {hp::send stop}
    set ev [wait_for 4]
    hp::send q
    wait_for 6
    list $err [lindex $ev 0 0] [string match {stopped at step 00*} [lindex $ev 0 1]] \
        [lindex $ev 1 0] [lindex $ev 1 1] [llength [lsearch -all -glob [lindex $ev 1 2] >*]] \
        [lindex $ev 2 0] [lindex $ev 3 0]
} -result {{} message 1 program run 1 stack stack}

test exe-3 {missing exe reports an error} -setup {
    set saved $hp::script_dir
    set hp::script_dir /nonexistent
    set hp::exe /nonexistent/hp
} -body {
    string match {failed to start /nonexistent/hp:*} [hp::start $cbs]
} -cleanup {
    set hp::script_dir $saved
    set hp::exe ./hp
} -result 1


# --- manual: which lines the GUI keeps for itself --------------------------

test route-1 {??, ??words and ?name open the manual; ? and other lines go to hp} {
    lmap c {?? ?units ?functions-trig-tan ?fix2 ? ??sin {?? two words} ?|| ?-- ?Units {?a b} 2? {? drop}} {
        gui::is_manual_request $c
    }
} {1 1 1 1 0 1 1 1 1 1 0 0 0}

test route-2 {nothing hp understands starts with ? except ? itself} -constraints exe -body {
    set out [exec -ignorestderr -- [hp::find_exe] "?units ?? ?fix =" << {}]
    regexp -all {\?\?\?} $out
} -result 3

# --- manual: the viewer (needs Tk) -------------------------------------------

testConstraint tk [expr {![catch {package require Tk}]}]
if {[testConstraint tk]} {
    wm withdraw .
    set mf [manual::create [ttk::frame .mtest]]
    manual::load [file join $hp::script_dir MANUAL.md]
}

proc view_text {} { $manual::w(text) get 1.0 end-1c }

test view-1 {a topic shows its section, heading first after the links} -constraints tk -body {
    manual::show ?units
    set t [view_text]
    list [string match "Contents*" $t] [string match "*\nUnits  ?units\n*" $t] \
        [string match "*In this section: *" $t] [string match "*## Accuracy*" $t]
} -result {1 1 1 0}

test view-2 {?? shows the contents, a blank line before each major section} -constraints tk -body {
    manual::show ??
    set t [view_text]
    list [string match "The hp calculator manual\n*" $t] \
        [string match "*\n\n?functions  Functions*" $t] [string match "*The whole manual*" $t] \
        [expr {[regexp -all {\n\n\?[a-z]+  } $t]
               == [llength [mdview::children $manual::doc {}]]}]
} -result {1 1 1 1}

test view-3 {an unknown topic lists the candidates} -constraints tk -body {
    manual::show ?functions-zz
    string match "?functions-zz: no topic 'zz' under ?functions.*?functions-trig*" [view_text]
} -result 1

proc shown_path {} { mdview::path $manual::doc $manual::shown }

test view-3a {a name alone opens its section at any depth} -constraints tk -body {
    manual::show ?sin
    list [shown_path] [string match "*\nsin  ?functions-trig-sin\n*" [view_text]]
} -result {functions-trig-sin 1}

test view-3b {a command opens its section as it is typed} -constraints tk -body {
    lmap c {?|| ?-- ?fix2 ?m3+ ?-> ?x<=y ?W} {
        manual::show $c
        shown_path
    }
} -result {operators-hypot operators-negate display-places memories units-to programs-tests functions-special-lambertw}

test view-3c {a name with several sections lists them} -constraints tk -body {
    manual::show ?commands
    set t [view_text]
    list $manual::shown [string match "?commands could mean more than one topic:*" $t] \
        [string match "*?stack-commands  Stack commands\n*?complex-commands  Complex commands\n*" $t]
} -result {{} 1 1}

test view-3d {??words searches the text} -constraints tk -body {
    manual::show {??hermitian conjugate}
    set t [view_text]
    list [regexp {^\?\?hermitian conjugate: \d+ sections\n} $t] \
        [string match "*\nMatrix commands  ?matrices-transpose\n    *" $t] \
        [string match "*\nContents\n" $t]
} -result {1 1 1}

test view-3e {a word that is no topic falls through to the search} -constraints tk -body {
    manual::show ?oscillates
    set t [view_text]
    list [string match "?oscillates: no topic 'oscillates'. It is mentioned in:*" $t] \
        [string match "*\nEigenvalues  ?matrices-ev\n*" $t]
} -result {1 1}

test view-3f {nothing found lists the topics} -constraints tk -body {
    set r {}
    foreach q {?zebra ??zebra} {
        manual::show $q
        lappend r [string match "$q: nothing in the manual has 'zebra'. The topics are:*?units  Units*" [view_text]]
    }
    set r
} -result {1 1}

test view-3g {a link in a result opens the section} -constraints tk -body {
    manual::show ??oscillates
    set tw $manual::w(text)
    set hit {}
    foreach t [$tw tag names] {
        if {[string match l:* $t] && [$tw get {*}[$tw tag ranges $t]] eq {Eigenvalues}} {
            set hit [$manual::v link_command $t]
        }
    }
    uplevel #0 $hit
    shown_path
} -result matrices-ev

test view-4 {search highlights and moves to a match} -constraints tk -body {
    manual::show ?units
    $manual::w(find) delete 0 end
    $manual::w(find) insert 0 Fahrenheit
    set at [manual::find]
    list [expr {$at ne {}}] [expr {[llength [$manual::w(text) tag ranges found]] > 0}]
} -result {1 1}

test view-5 {links in the view go to their topics} -constraints tk -body {
    manual::show ?intro
    # the 'Running hp' link in the text: its tag's binding shows that topic
    set tw $manual::w(text)
    set hit {}
    foreach t [$tw tag names] {
        if {[string match l:* $t] && [$tw get {*}[$tw tag ranges $t]] eq {Running hp}} {
            set hit [$manual::v link_command $t]
        }
    }
    uplevel #0 $hit
    list $hit [mdview::path $manual::doc $manual::shown]
} -result {{manual::follow running-hp} running}

test view-7 {A+ and A- resize the manual's text} -constraints tk -body {
    set f [$manual::w(text) cget -font]
    set before [font actual $f -size]
    manual::resize 1.15
    set bigger [expr {abs([font actual $f -size]) > abs($before)}]
    manual::resize [expr {1/1.15}]
    list $bigger [expr {[font actual $f -size] == $before}]
} -result {1 1}

test view-8 {the whole manual opens as an outline: ## open, ### and #### shut} -constraints tk -body {
    manual::show_all
    set d $manual::doc
    lmap t {functions functions-powers functions-powers-sq} {
        $manual::v folded [dict get [mdview::lookup $d $t] index]
    }
} -result {0 1 1}

test view-9 {a topic view opens unfolded; its own heading does not fold} -constraints tk -body {
    manual::show ?functions
    set d $manual::doc
    set i [dict get [mdview::lookup $d functions] index]
    set k [dict get [mdview::lookup $d functions-powers] index]
    list [$manual::v foldable $i] [$manual::v foldable $k] [$manual::v folded $k]
} -result {0 1 0}

test view-6 {a missing manual says so} -constraints tk -body {
    set saved $manual::doc
    set manual::doc {}
    manual::show ?units
    set t [view_text]
    set manual::doc $saved
    string match "The manual could not be read*" $t
} -result 1

# --- the Program pane and the Stop button (needs Tk) -------------------------

if {[testConstraint tk]} {
    gui::build
    # hp::send goes nowhere: these tests are about what the window asks for
    rename hp::send hp::send_real
    proc hp::send {cmd} { lappend ::sent $cmd }
}
proc pane_text {} { $gui::w(prog) get 1.0 end-1c }
proc pane_shown {} { expr {[winfo manager $gui::w(progf)] ne {}} }

test pane-1 {no program: no pane, Stop disabled} -constraints tk -body {
    list [pane_shown] [$gui::w(stop) cget -state]
} -result {0 disabled}

test pane-2 {a program shows the pane with its steps, Stop enabled} -constraints tk -body {
    gui::on_program run {{ 001 lbl .a} { 002 1} { 003 +}}
    list [pane_shown] [pane_text] [$gui::w(prog) tag ranges mark] \
        [string equal [$gui::w(stop) cget -state] normal]
} -result [list 1 " 001 lbl .a\n 002 1\n 003 +" {} 1]

test pane-3 {the marked step is highlighted} -constraints tk -body {
    gui::on_program run {{ 001 lbl .a} {>002 1} { 003 +}}
    $gui::w(prog) tag ranges mark
} -result {2.0 3.0}

test pane-4 {recording: the pane says so and Stop is off, even with no steps} -constraints tk -body {
    gui::on_program rec {}
    list [pane_shown] [$gui::w(progf) cget -text] [$gui::w(stop) cget -state]
} -result {1 {Program (recording)} disabled}

test pane-5 {an empty program that is not recording hides the pane} -constraints tk -body {
    gui::on_program run {}
    list [pane_shown] [$gui::w(progf) cget -text]
} -result {0 Program}

test pane-6 {the step number of a listing line} -constraints tk -body {
    lmap l {{>003 gto .top} { 012 +} { 1000 rtn} {} {no program} { 004}} { gui::step_at $l }
} -result {3 12 1000 {} {} 4}

test pane-7 {Button-1 on a step moves the pointer there, only when recording} -constraints tk -body {
    set ::sent {}
    gui::on_program rec {{ 001 lbl .a} {>002 1} { 003 +}}
    gui::pick_step $gui::w(prog) 3.2
    gui::on_program run {{ 001 lbl .a} { 002 1} { 003 +}}
    gui::pick_step $gui::w(prog) 3.2
    set ::sent
} -result {{at 3}}

test pane-8 {Stop sends stop} -constraints tk -body {
    set ::sent {}
    $gui::w(stop) invoke
    set ::sent
} -result stop

test pane-9 {the pane keeps its place: History, Program, Stack, entry} -constraints tk -body {
    gui::on_program run {{ 001 rtn}}
    lmap p [pack slaves .] {
        expr {$p in [list $gui::w(cmdf) $gui::w(stackf) $gui::w(progf) $gui::w(histf)] ? $p : [continue]}
    }
} -result {.cmd .stackf .progf .histf}


cleanupTests
