# Tests for the hp namespace of hp_tk.tcl - the exe side of the GUI. Runs
# under plain tclsh: ::hp_tk_nogui stops hp_tk.tcl starting Tk.
#
#   unit        hp::parse_line fed recorded lines; the callbacks it fires
#               are logged and checked
#   functional  the real ./hp driven through hp::start / hp::send

package require tcltest
namespace import tcltest::*

set ::hp_tk_nogui 1
source [file join [file dirname [file normalize [info script]]] hp_tk.tcl]

# Callback recorder: every event lands in ::events as {event args...}.
proc record {args} { lappend ::events $args }
set cbs [dict create stack {record stack} message {record message} \
    exited {record exited}]

proc feed {lines} {
    set ::events {}
    set hp::regbuf {}
    set hp::callbacks $::cbs
    foreach l $lines { hp::parse_line $l }
    return $::events
}

# --- unit: parse_line -------------------------------------------------------

test parse-1 {single x: line is a complete dump} {
    feed {{x: 7.000000}}
} {{stack {{x: 7.000000}}}}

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

test parse-6 {other text is an info message} {
    feed {{hp version 1.0}}
} {{message {hp version 1.0} info}}

test parse-7 {'???' elsewhere in a line is not an error} {
    feed {{what is ??? this ???x}}
} {{message {what is ??? this ???x} info}}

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
    feed {{-40.000000 degF = -40.000000 °C} {y: 1} {x: -40.000000}}
} {{message {-40.000000 degF = -40.000000 °C} info} {stack {{y: 1} {x: -40.000000}}}}

test parse-13 {a comma-mode dump is a stack event like any other} {
    feed {{y: (1,500000;2,000000)} {x: 2,500000}}
} {{stack {{y: (1,500000;2,000000)} {x: 2,500000}}}}

test parse-14 {a comma-mode error line is an error} {
    feed {{2.5 ???} {x: 0,000000}}
} {{message {2.5 ???} error} {stack {{x: 0,000000}}}}

test fire-1 {missing callback is ignored} {
    set hp::callbacks {}
    hp::fire stack {{x: 1}}
} {}

test stack-size-1 {stack size matches the exe} {
    hp::stack_size
} 5

# --- functional: drive the real exe -----------------------------------------

testConstraint exe [file executable [hp::find_exe]]

proc wait_for {n} {
    set id [after 5000 {set ::timeout 1}]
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
} -result {{} {{stack {{x: 7.000000}}} {message {foo ???} error} {stack {{x: 7.000000}}} exited}}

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
} -result {{} {{stack {{x: 5,000000}}} {message {2.5 ???} error} {stack {{x: 5,000000}}} exited}}

test exe-5 {several arguments: comma and complex together} -constraints exe -setup {
    set ::events {}
} -body {
    set err [hp::start $cbs {-comma -c}]
    hp::send {(1,5;2)}
    hp::send q
    list $err [wait_for 2]
} -result {{} {{stack {{x: (1,500000;2,000000)}}} exited}}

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


cleanupTests
