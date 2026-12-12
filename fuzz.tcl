#!/usr/bin/env tclsh
# kate: syntax Tcl/Tk;
#
# fuzz.tcl - random sessions for hp, looking for a crash, a hang, or an
# Infinity or NaN left on the stack.
#
#   tclsh fuzz.tcl ?-n sessions? ?-seed n? ?-keep dir? ?hp command ...?
#
# Two generators take turns:
#   grammar   tokens drawn from every command hp has (the case lists of the
#             dispatcher and the function table, as test_manual.tcl reads
#             them), numbers chosen to sit at the edges, and the words of
#             lists, matrices and programs
#   mutation  what test_hp.tcl types, with tokens dropped, doubled, swapped
#             or replaced
#
# A session is its lines on the standard input of `hp -np`. It fails when hp
# ends on a signal or with a run-time error, runs past the time limit with
# no loop of its own making, or shows Infinity or NaN in a stack. Each
# failure is written to the -keep directory (default: none, shown only) as
# the lines that were typed, so that `hp -np < file` repeats it.
#
# The same seed gives the same sessions. `make fuzz` runs it; it is not part
# of `make check`, since by its nature it does not give the same answer twice
# unless told the seed.

namespace eval fuzz {
    variable dir      [file dirname [file normalize [info script]]]
    variable hp       ./hp
    variable sessions 2000
    variable seed     [clock seconds]
    variable keep     {}
    variable limit    10        ;# seconds a session may run
    variable words    {}        ;# every command
    variable corpus   {}        ;# what test_hp.tcl types
    variable failed   0
    variable slow     0

    # Numbers at the edges of what a double, a factorial, a matrix size and
    # the reader of numbers will take
    variable numbers {
        0 1 -1 2 3 10 0.1 0.5 -0.5 90 180 360 1e16 1e17 170 171 -171 33 32
        1e308 -1e308 1.7976931348623157e308 1e-308 1e-320 5e-324 1e400 1e-400
        1e15 1e-15 255 256 1000 999999999999 i -i 1+i 1e308+1e308i 0+0i
        (1,90)p 1,2 3,4 1e308,1 12in 5'11" 1e308mi 100c 1e30f nan inf -inf pi e
    }
    # Words that open and close things, and the names a program uses
    variable structure {
        \{ \} [ ] [[ ]] prgm prgm lbl gto gsb rtn solve integ .f .g .h a b
        S S cls cl undo drop xy = stat list at sst bst del
    }
}

# The source of hp beside this script, or in src/ (the git mirror)
proc fuzz::source_lines {name} {
    variable dir
    foreach path [list [file join $dir $name] [file join $dir src $name]] {
        if {![file exists $path]} continue
        set f [open $path r]
        fconfigure $f -encoding utf-8
        set lines [split [read $f] \n]
        close $f
        return $lines
    }
    return {}
}

# Every command: the quoted names of the case lists and of the function table
proc fuzz::read_words {} {
    variable words
    set found {}
    foreach {file pattern} {
        calc_token_sm.f90 {^\s*case\s*\((.*)\)\s*$}
        rpn_stack_sm.f90  {^\s*call add_(?:op|root_step)\s*\((.*)\)\s*$}
    } {
        foreach line [source_lines $file] {
            if {![regexp $pattern $line -> names]} continue
            foreach {- name} [regexp -all -inline {'([^']+)'} $names] {
                dict set found $name 1
            }
        }
    }
    # q and quit end a session, which finds nothing
    set words [lsearch -all -inline -not -regexp [dict keys $found] {^(q|quit)$}]
}

# What test_hp.tcl types: the command string of each of its checks
proc fuzz::read_corpus {} {
    variable corpus
    foreach line [source_lines test_hp.tcl] {
        if {[regexp {^check\s+(?:""|\{\}|"-c")\s+\{(.*)\}\s+"} $line -> typed]} {
            lappend corpus $typed
        }
    }
}

proc fuzz::pick {list} {
    lindex $list [expr {int(rand()*[llength $list])}]
}

# One token of the grammar: a command more often than not
proc fuzz::token {} {
    variable words
    variable numbers
    variable structure
    set r [expr {rand()}]
    if {$r < 0.45} { return [pick $words] }
    if {$r < 0.80} { return [pick $numbers] }
    if {$r < 0.95} { return [pick $structure] }
    # a number of its own
    return [format %.6g [expr {(rand() - 0.5) * 10.0**int(rand()*40 - 20)}]]
}

proc fuzz::grammar_session {} {
    set lines {}
    for {set l [expr {1 + int(rand()*4)}]} {$l > 0} {incr l -1} {
        set line {}
        for {set t [expr {1 + int(rand()*12)}]} {$t > 0} {incr t -1} {
            lappend line [token]
        }
        lappend lines [join $line " "]
    }
    return $lines
}

# A line of the corpus with a few of its tokens changed
proc fuzz::mutated {typed} {
    set tokens [split $typed " "]
    for {set m [expr {1 + int(rand()*3)}]} {$m > 0} {incr m -1} {
        set n [llength $tokens]
        if {$n == 0} break
        set i [expr {int(rand()*$n)}]
        switch [expr {int(rand()*5)}] {
            0 { set tokens [lreplace $tokens $i $i] }
            1 { set tokens [linsert $tokens $i [lindex $tokens $i]] }
            2 { set tokens [lreplace $tokens $i $i [token]] }
            3 { set tokens [linsert $tokens $i [token]] }
            4 {
                set j [expr {int(rand()*$n)}]
                set a [lindex $tokens $i]
                lset tokens $i [lindex $tokens $j]
                lset tokens $j $a
            }
        }
    }
    return [join $tokens " "]
}

proc fuzz::mutation_session {} {
    variable corpus
    set lines {}
    for {set l [expr {1 + int(rand()*3)}]} {$l > 0} {incr l -1} {
        lappend lines [mutated [pick $corpus]]
    }
    return $lines
}

# Run one session; the reason it failed, or nothing. `timed out` is a
# failure only when the session has no loop or wait of its own.
proc fuzz::verdict {lines} {
    variable hp
    variable limit
    set input [join $lines \n]\n
    set status [catch {
        exec -ignorestderr -- timeout -s KILL $limit {*}$hp -np << $input 2>@1
    } out options]
    if {$status} {
        set code [dict get $options -errorcode]
        switch [lindex $code 0] {
            CHILDKILLED {
                if {[lindex $code 2] ne "SIGKILL"} { return "ended on [lindex $code 2]" }
                if {[regexp {\m(gto|gsb|solve|integ|pse|S|Σ)\M} $input]} { return slow }
                return "ran for more than $limit s"
            }
            CHILDSTATUS {
                if {[lindex $code 2] == 137} {
                    if {[regexp {\m(gto|gsb|solve|integ|pse|S|Σ)\M} $input]} { return slow }
                    return "ran for more than $limit s"
                }
                return "ended with status [lindex $code 2]"
            }
        }
    }
    if {[regexp {forrtl|Fortran runtime|Backtrace|fatal|SIGSEGV|EditCommon} $out]} {
        return "a run-time error: [lindex [regexp -inline {[^\n]*(?:forrtl|Fortran runtime|fatal|SIGSEGV|EditCommon)[^\n]*} $out] 0]"
    }
    # A stack is a line with no ??? in it; a refusal may quote what was typed
    foreach line [split $out \n] {
        if {[string first ??? $line] >= 0} continue
        if {[regexp {\m(Infinity|NaN)\M} $line]} { return "[lindex [regexp -inline {Infinity|NaN} $line] 0] on the stack" }
    }
    return {}
}

proc fuzz::report {n lines why} {
    variable keep
    variable failed
    incr failed
    puts "FAIL session $n: $why"
    foreach line $lines { puts "    [string range $line 0 200]" }
    if {$keep eq {}} return
    file mkdir $keep
    set f [open [file join $keep session-$n.txt] w]
    fconfigure $f -encoding utf-8
    puts $f [join $lines \n]
    close $f
}

proc fuzz::main {argv} {
    variable hp
    variable sessions
    variable seed
    variable keep
    variable failed
    variable slow
    variable corpus
    variable words

    while {[llength $argv] > 0 && [string match -* [lindex $argv 0]]} {
        set argv [lassign $argv option value]
        switch -- $option {
            -n      { set sessions $value }
            -seed   { set seed $value }
            -keep   { set keep $value }
            default { puts stderr "fuzz.tcl: no option $option"; exit 2 }
        }
    }
    if {[llength $argv] > 0} { set hp $argv }

    read_words
    read_corpus
    if {[llength $words] == 0 || [llength $corpus] == 0} {
        puts stderr "fuzz.tcl: no commands or no tests found beside the script"
        exit 2
    }
    expr {srand($seed)}
    puts "fuzz: $sessions sessions of $hp, seed $seed\
          ([llength $words] commands, [llength $corpus] lines of tests)"
    for {set n 1} {$n <= $sessions} {incr n} {
        if {$n % 2} { set lines [grammar_session] } else { set lines [mutation_session] }
        set why [verdict $lines]
        if {$why eq "slow"} {
            incr slow
        } elseif {$why ne {}} {
            report $n $lines $why
        }
    }
    puts "fuzz: sessions $sessions  failed $failed  stopped at the time limit in a loop of their own $slow  (seed $seed)"
    exit [expr {$failed > 0}]
}

fuzz::main $argv
