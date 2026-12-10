#!/usr/bin/env wish

# Tk front-end for the hp calculator exe, for desktop wish and AndroWish on
# Android - drive the calculator without a terminal.
#
#   wish hp_tk.tcl                    (desktop)
#   wish hp_tk.tcl -- -comma -c       (desktop, with options for hp)
#
# Arguments are handed to hp unchanged, so any hp option works: -comma for
# decimal-comma mode, -c for complex mode. Put them after '--': wish keeps
# the options it recognises for itself, by abbreviation too ('-c' alone is
# taken as -colormap). AndroWish has no command line; type 'comma' there.
#
# On Android (AndroWish) the calculator binary is shipped inside the APK as
# lib/<abi>/libhp.so, which the installer extracts into the app's
# nativeLibraryDir - the only location an app is permitted to exec from. That
# directory is on LD_LIBRARY_PATH, so find_exe locates libhp.so there. On the
# desktop nothing matches and it falls back to the hp next to this script
# (hp.exe on Windows).
#
# On Windows the GUI is shipped as one freeWrap executable (make wingui) with
# hp.exe inside it. A program cannot be run from inside the wrapped archive,
# so find_exe copies hp.exe out to a temporary directory first.
#
# hp is launched as 'hp -v -np -w [args]': verbose (dump the whole stack after
# every command), no prompt, and the window's own mode. Each dump is a run of
# newline-terminated register lines 't:'/'s:'/'z:'/'y:'/'x:', top-to-bottom,
# always ending with 'x:'. The protocol is therefore purely line-based:
# register lines accumulate and the 'x:' line completes a dump.
#
# With -w hp also sends the program listing whenever it has changed: a line
# '@begin rec' (recording) or '@begin run', one line per step as 'list' shows
# it after an '@' ('@>003 gto top', '@ 004 +': the '>' marks the edit pointer
# when recording, else the step a stopped program stands at) and '@end'. And
# a line sent while a program runs stops it, which is all the Stop button does.
#
# Two namespaces, with a one-way dependency gui -> hp:
#   hp   talks to the exe: starts it, sends commands, parses its output. It
#        knows nothing about Tk; it reports what it reads by firing the
#        callbacks it was given in hp::start (stack / message / program /
#        exited).
#   gui  owns every widget. It builds the window, turns user input into
#        hp::send calls and renders the events hp fires.
#
# Layout (portrait): a scrolling History transcript (top, expands), the
# Program listing (only while there is a program), the live Stack and a
# single-line entry (bottom) with the Stop and manual buttons.
#
# The manual (MANUAL.md, shown by hp_manual.tcl) opens from the '?' button,
# or by typing ?? (contents), ?name (a command or a section: ?sin, ?units)
# or ??words (a search of the text).
# Those lines are the GUI's; a bare '?' still goes to hp (its status line).
# On the desktop the manual has its own window; on AndroWish the app is one
# borderless window, so the manual replaces the calculator panes until Back.
#
# Setting ::hp_tk_nogui before sourcing loads the namespaces without starting
# the GUI (used by test_hp_tk.tcl).

# The directory of this script, which holds hp_manual.tcl, mdview.tcl,
# dragscroll.tcl, MANUAL.md and hp.
# Inside a freeWrap archive the script's /zvfs path is already complete, and
# file normalize would put a drive letter on it on Windows, leaving the archive.
namespace eval hp {
    variable script_dir [apply {{path} {
        if {[lindex [file system $path] 0] eq "native"} {
            set path [file normalize $path]
        }
        file dirname $path
    }} [info script]]
}

# Drag-to-scroll for the History pane on a touch screen (mdview uses it too);
# without it the panes scroll only by their scrollbars.
catch {source [file join $hp::script_dir dragscroll.tcl]}

# Without hp_manual.tcl the calculator still works; asking for the manual
# then reports why it is missing.
if {[catch {source [file join $hp::script_dir hp_manual.tcl]} \
        ::hp_manual_error]} {
    namespace eval manual {}
} else {
    unset ::hp_manual_error
}

namespace eval hp {
    variable exe        {./hp}  ;# fallback path to the calculator
    variable script_dir         ;# set above, before the manual is sourced
    variable chan       {}      ;# pipe channel to the child
    variable regbuf     {}      ;# stack register lines seen since the last 'x:'
    variable listing    {}      ;# inside a program listing: {mode steps}
    variable callbacks  {}      ;# dict event -> command prefix
    variable nregs      5       ;# hp's stack size, fixed at compile time

    # Locate the calculator executable. On AndroWish it is shipped as libhp.so
    # in the app's nativeLibraryDir, which Android places on LD_LIBRARY_PATH;
    # on the desktop use the hp (hp.exe) beside this script, else the fallback.
    proc find_exe {} {
        variable exe
        variable script_dir
        if {[info exists ::env(LD_LIBRARY_PATH)]} {
            foreach dir [split $::env(LD_LIBRARY_PATH) :] {
                set cand [file join $dir libhp.so]
                if {[file exists $cand]} { return $cand }
            }
        }
        set name [expr {$::tcl_platform(platform) eq "windows" ? "hp.exe" : "hp"}]
        set cand [file join $script_dir $name]
        if {![file exists $cand]} { return $exe }
        if {[lindex [file system $cand] 0] ne "native"} {
            return [native_copy $cand]
        }
        return $cand
    }

    # Copy a file out of a virtual file system (the freeWrap archive) so it
    # can be run. The directory is named after the file's time stamp, so a
    # new build is never shadowed by the copy an older one left behind, and a
    # copy that is still running (a second instance) is reused, not rewritten.
    proc native_copy {path} {
        set tmp [expr {[info exists ::env(TEMP)] ? $::env(TEMP) : "/tmp"}]
        set dir [file join $tmp hpcalc-[file mtime $path]]
        set dest [file join $dir [file tail $path]]
        if {![file exists $dest] || [file size $dest] != [file size $path]} {
            file mkdir $dir
            file copy -force $path $dest
        }
        return $dest
    }

    proc stack_size {} {
        variable nregs
        return $nregs
    }

    # Start the exe. cbs is a dict of command prefixes, invoked as
    #   stack   {regs}        a complete dump, register lines top-to-bottom
    #   message {text kind}   any other line; kind is error (hp's
    #                         '<cmd> ???' form) or info
    #   program {mode steps}  the program has changed; mode is rec or run,
    #                         steps are as listed, each after its mark
    #                         column ('>003 gto top', ' 004 +')
    #   exited  {}            the exe has gone (quit or died)
    # exe_args are extra options for the exe (e.g. -comma), after its own.
    # Returns {} on success, else the error message.
    proc start {cbs {exe_args {}}} {
        variable chan
        variable callbacks $cbs
        variable regbuf {}
        variable listing {}
        set exe [find_exe]
        if {[catch {open "|[list $exe -v -np -w {*}$exe_args]" r+} err]} {
            set chan {}
            return "failed to start $exe: $err"
        }
        set chan $err
        # hp reads and writes UTF-8 (the degree sign, the multiply and divide
        # signs) whatever the system encoding, a legacy code page on Windows
        fconfigure $chan -blocking 0 -buffering line \
            -encoding utf-8 -translation {auto lf}
        fileevent $chan readable hp::on_readable
        return {}
    }

    proc fire {event args} {
        variable callbacks
        if {[dict exists $callbacks $event]} {
            {*}[dict get $callbacks $event] {*}$args
        }
    }

    proc send {cmd} {
        variable chan
        if {$chan eq {}} return
        puts $chan $cmd
        flush $chan
    }

    proc quit {} {
        send q
    }

    # --- output parsing ---------------------------------------------------

    proc on_readable {} {
        variable chan
        while {[gets $chan line] >= 0} {
            parse_line $line
        }
        if {[eof $chan]} {
            on_eof
        }
    }

    proc parse_line {line} {
        variable regbuf
        variable listing
        set line [string trimright $line "\r"]
        # A program listing. Only '@begin rec|run' opens one, so an error
        # that echoes a mistyped '@word' is still a message.
        if {$listing ne {}} {
            lassign $listing mode steps
            if {$line eq "@end"} {
                set listing {}
                fire program $mode $steps
                return
            } elseif {[string index $line 0] eq "@"} {
                lappend steps [string range $line 1 end]
                set listing [list $mode $steps]
                return
            }
            set listing {}
        } elseif {[regexp {^@begin (rec|run)$} $line -> mode]} {
            set listing [list $mode {}]
            return
        }
        if {[regexp {^[a-z]: } $line]} {
            lappend regbuf $line
            if {[string match {x:*} $line]} {
                set regs $regbuf
                set regbuf {}
                fire stack $regs
            }
        } elseif {$line ne {}} {
            set regbuf {}
            # hp flags errors as '<cmd> ???', optionally followed by a reason
            # ('+ ??? needs 2 operands').
            set kind [expr {[regexp {^\S+ \?\?\?( |$)} $line] ? {error} : {info}}]
            fire message $line $kind
        }
    }

    proc on_eof {} {
        variable chan
        catch {close $chan}
        set chan {}
        fire exited
    }
}

namespace eval gui {
    variable w      ;# array of widget paths
    variable prog_mode  run    ;# rec while hp is recording
    variable prog_shown 0      ;# the Program pane is packed
    variable prog_rows  6      ;# its height in lines

    # A line that opens the manual instead of going to hp: ??, ??words to
    # search, or ?name (one token; a ? on its own is the status, for hp)
    proc is_manual_request {cmd} {
        return [regexp {^\?(\?.*|\S+)$} $cmd]
    }

    proc run {} {
        variable w
        package require Tk
        build
        set err [hp::start [dict create \
            stack   gui::on_stack \
            message gui::on_message \
            program gui::on_program \
            exited  gui::on_exited] $::argv]
        if {$err ne {}} {
            to_history "-- $err --" error
            $w(entry) configure -state disabled
            return
        }

        # Put the cursor in the entry at startup. Force it (there is no window
        # manager to assign focus under overrideredirect) and re-assert once the
        # pop-up has finished mapping/rescaling, since an immediate focus can be
        # dropped as Android settles the surface. (The soft keyboard is left to
        # appear on the first tap - focus alone does not raise it on AndroWish,
        # and auto-raising it gained nothing since a tap is needed to type.)
        focus -force $w(entry)
        after 400 [list catch [list focus -force $w(entry)]]
    }

    proc build {} {
        variable w
        wm title . {hp calculator}

        # Stack pane (bottom, above the entry): one line per register, no
        # scrolling.
        set sf [ttk::labelframe .stackf -text Stack -padding 2]
        set s_tw [text $sf.t -width 24 -height [hp::stack_size] \
            -font TkFixedFont -wrap none -state disabled]
        grid $s_tw -sticky nsew
        grid columnconfigure $sf 0 -weight 1
        grid rowconfigure $sf 0 -weight 1

        # History pane (top): scrolling transcript.
        set hf [ttk::labelframe .histf -text History -padding 2]
        set h_tw [text $hf.t -width 24 -height 12 -font TkFixedFont -wrap none \
            -state disabled]
        set h_sb [ttk::scrollbar $hf.sb -orient vertical -command [list $h_tw yview]]
        $h_tw configure -yscrollcommand [list $h_sb set]
        if {[llength [info commands dragscroll::attach]]} {
            dragscroll::attach $h_tw
        }
        $h_tw tag configure error -foreground red
        grid $h_tw -row 0 -column 0 -sticky nsew
        grid $h_sb -row 0 -column 1 -sticky ns
        grid columnconfigure $hf 0 -weight 1
        grid rowconfigure $hf 0 -weight 1

        # Program pane (between History and Stack): the listing, shown only
        # while there is a program. Button-1 on a step moves the edit pointer
        # there when recording. On a touch screen the listing drags to scroll,
        # so the step is taken on release and only if the press was a tap.
        variable prog_rows
        set pf [ttk::labelframe .progf -text Program -padding 2]
        set p_tw [text $pf.t -width 24 -height $prog_rows -font TkFixedFont \
            -wrap none -state disabled -cursor {}]
        set p_sb [ttk::scrollbar $pf.sb -orient vertical -command [list $p_tw yview]]
        $p_tw configure -yscrollcommand [list $p_sb set]
        if {[llength [info commands dragscroll::attach]]} {
            dragscroll::attach $p_tw
        }
        $p_tw tag configure mark -background {#ffe9a8}
        bind $p_tw <ButtonRelease-1> {gui::pick_step %W @%x,%y}
        grid $p_tw -row 0 -column 0 -sticky nsew
        grid $p_sb -row 0 -column 1 -sticky ns
        grid columnconfigure $pf 0 -weight 1
        grid rowconfigure $pf 0 -weight 1

        # Classic entry, not ttk::entry: the SDLtk ttk theme on AndroWish ignores
        # -fieldbackground, so the pale-green field never appeared there. A plain
        # entry's -background is honoured on both the desktop and AndroWish.
        set cf   [ttk::frame .cmd]
        set cf_e [entry $cf.entry -background {#ccffcc} -relief sunken \
            -borderwidth 1]
        set cf_m [ttk::button $cf.manual -text ? -width 2 \
            -command {gui::open_manual ??}]
        set cf_s [ttk::button $cf.stop -text Stop -width 5 -state disabled \
            -command gui::stop]
        pack $cf_m -side right -padx {4 0}
        pack $cf_s -side right -padx {4 0}
        pack $cf_e -side left -fill x -expand 1

        # Portrait: History (scrollback) over Program over Stack over command
        # entry. The Program pane takes a fixed height when it is shown. The
        # Stack and the entry are essential and must never be pushed off a
        # shrinking window; the History transcript is the pane that may give
        # way. pack expresses that priority: slaves packed first are given their
        # requested space, and only the last -expand slave (History) absorbs the
        # slack - so when the window is short the transcript shrinks (and clips)
        # while the Stack and input line stay put. grid, by contrast, lays out
        # from the top and lets the bottom rows fall off the edge, which is why
        # the Stack and entry vanished when the pop-up was dragged smaller.
        # Inset the content from the toplevel edges. Under overrideredirect the
        # panes otherwise sit flush against the One UI pop-up window, so the
        # labelframe left/right borders are clipped and the entry's bottom
        # corners disappear into the window's rounded corners. A margin all round
        # - with extra at the bottom to clear the corner radius - keeps every
        # edge visible. (padx/pady here are the knobs to bump if a device rounds
        # its corners more aggressively.)
        bind $cf_e <Return> gui::submit
        wm protocol . WM_DELETE_WINDOW gui::quit
        array set w [list hist $h_tw stack $s_tw entry $cf_e prog $p_tw \
            stop $cf_s cmdf $cf stackf $sf progf $pf histf $hf]
        pack_panes
        if {![info exists ::hp_manual_error]} {
            manual::load [file join $hp::script_dir MANUAL.md]
        }

        # On AndroWish the SDL surface fills the whole Android window (the device
        # screen in fullscreen, or the freeform/pop-up window in multi-window
        # mode), but '.' shrink-wraps to its requested size and sits top-left,
        # leaving the rest of the surface black. Drop the SDLtk window decorations
        # (otherwise their borders/title bar are clipped against the surface,
        # taking the close button and bottom row off the edges) and pin '.' to the
        # real drawable so the content fills it. The borg command exists only
        # under AndroWish; the desktop just gets a fixed starting size.
        if {[llength [info commands borg]]} {
            wm overrideredirect . 1
            bind . <Configure> {if {{%W} eq {.}} {gui::fit_root}}
            # Android can resize the SDL surface WITHOUT a <Configure> on '.' -
            # while the window settles after launch, and (One UI 8) whenever the
            # pop-up is resized or the app leaves fullscreen - leaving '.' stuck
            # at its old, larger size so the Stack and entry fall outside the
            # window. sdltk size is the only reliable source, so keep watching
            # it; fit_root is a no-op while the size matches.
            poll_root
        } else {
            wm geometry . 600x480
        }
    }

    # The calculator panes, packed in priority order (see build); the
    # Program pane only while there is a program
    proc pack_panes {} {
        variable w
        variable prog_shown
        forget_panes
        pack $w(cmdf)   -side bottom -fill x           -padx 8 -pady {2 16}
        pack $w(stackf) -side bottom -fill x           -padx 8 -pady 2
        if {$prog_shown} {
            pack $w(progf) -side bottom -fill x        -padx 8 -pady 2
        }
        pack $w(histf)  -side top -fill both -expand 1 -padx 8 -pady {4 2}
    }

    proc forget_panes {} {
        variable w
        foreach p {cmdf stackf progf histf} { pack forget $w($p) }
    }

    # True while the manual has taken the place of the panes (AndroWish)
    proc manual_open {} {
        variable w
        return [expr {[info exists w(manual)] && [winfo manager $w(manual)] ne {}
            && [winfo toplevel $w(manual)] eq "."}]
    }

    # Size '.' to the SDL surface. 'sdltk size' reports the actual drawable - the
    # screen in fullscreen and the pop-up window in multi-window mode - whereas
    # winfo screenwidth/height always report the whole display. Idempotent: the
    # guard makes a re-apply at the correct size a no-op (also avoids a
    # <Configure> feedback loop).
    proc fit_root {} {
        if {[catch {lassign [sdltk size] sw sh}]} return
        if {$sw > 0 && $sh > 0 &&
            ([winfo width .] != $sw || [winfo height .] != $sh)} {
            wm geometry . ${sw}x${sh}
        }
    }

    # Keep '.' fitted for the life of the app (AndroWish only).
    proc poll_root {} {
        fit_root
        after 500 gui::poll_root
    }

    # --- rendering --------------------------------------------------------

    proc to_history {text {tag {}}} {
        variable w
        $w(hist) configure -state normal
        $w(hist) insert end "$text\n" $tag
        $w(hist) see end
        $w(hist) configure -state disabled
    }

    # The stack displays from the bottom up: pad short dumps at the top.
    proc set_stack {regs} {
        variable w
        clear_stack
        set pad [expr {[hp::stack_size] - [llength $regs]}]
        $w(stack) configure -state normal
        $w(stack) insert end [string repeat "\n" $pad]
        $w(stack) insert end [join $regs "\n"]
        $w(stack) configure -state disabled
    }

    proc clear_stack {} {
        variable w
        $w(stack) configure -state normal
        $w(stack) delete 1.0 end
        $w(stack) configure -state disabled
    }

    # --- hp events --------------------------------------------------------

    proc on_stack {regs} {
        set_stack $regs
        to_history "  \u2192 [string trim [string range [lindex $regs end] 2 end]]"
    }

    proc on_message {text kind} {
        to_history $text [expr {$kind eq {error} ? {error} : {}}]
    }

    # The program has changed, or the place in it. The pane comes and goes
    # with the program; Stop is for a program that can run.
    proc on_program {mode steps} {
        variable w
        variable prog_mode $mode
        variable prog_shown
        set t $w(prog)
        $t configure -state normal
        $t delete 1.0 end
        $t insert end [join $steps "\n"]
        set at [lsearch -glob $steps >*]
        if {$at >= 0} {
            $t tag add mark [expr {$at + 1}].0 [expr {$at + 2}].0
        }
        $t configure -state disabled
        $w(progf) configure -text [expr {$mode eq "rec" ? "Program (recording)" : "Program"}]
        set show [expr {[llength $steps] > 0 || $mode eq "rec"}]
        if {$show != $prog_shown} {
            set prog_shown $show
            if {![manual_open]} pack_panes
        }
        if {$at >= 0} {
            # after the pane has its size, or 'see' has nothing to go by
            after idle [list catch [list $t see [expr {$at + 1}].0]]
        }
        $w(stop) configure -state [expr {
            [llength $steps] > 0 && $mode eq "run" ? "normal" : "disabled"}]
    }

    # hp has exited - the user quit it (q / quit / =) or it died. There is
    # nothing left to drive, so close the GUI too rather than leave a dead
    # window: on a phone it is fullscreen with no decorations, so a stranded
    # window can't be dismissed.
    proc on_exited {} {
        exit
    }

    # --- user input -------------------------------------------------------

    proc submit {} {
        variable w
        set cmd [string trim [$w(entry) get]]
        $w(entry) delete 0 end
        if {$cmd eq {}} return
        if {[is_manual_request $cmd]} {
            to_history ":: $cmd"
            open_manual $cmd
            return
        }
        command $cmd
    }

    # A line for hp, shown in the History as if typed
    proc command {cmd} {
        to_history ":: $cmd"
        clear_stack ;# the clear commands produce no dump to repaint it
        hp::send $cmd
    }

    # Stop button: any line stops a running program, and 'stop' does nothing
    # else. hp reports where it stopped.
    proc stop {} {
        hp::send stop
    }

    # Button-1 released on the listing at a text index: while recording, the
    # edit pointer goes to that step
    proc pick_step {tw index} {
        variable prog_mode
        if {$prog_mode ne "rec"} return
        if {[llength [info commands dragscroll::dragging]]
                && [dragscroll::dragging $tw]} return
        set n [step_at [$tw get "$index linestart" "$index lineend"]]
        if {$n ne {}} { command "at $n" }
    }

    # The step number of a listing line ('>003 gto top' -> 3), {} if none
    proc step_at {line} {
        if {![regexp {^[> ](\d+)( |$)} $line -> n]} { return {} }
        return [scan $n %d]
    }

    # --- the manual -------------------------------------------------------

    # Show the manual at topic (?? = contents). Desktop: its own window,
    # made once. AndroWish: a frame that takes the place of the calculator
    # panes (pack forget/pack keeps their order) until Back.
    proc open_manual {topic} {
        variable w
        if {[info exists ::hp_manual_error]} {
            to_history "-- no manual: $::hp_manual_error --" error
            return
        }
        if {[llength [info commands borg]]} {
            if {![info exists w(manual)]} {
                set w(manual) [manual::create [ttk::frame .manual] gui::close_manual]
            }
            forget_panes
            pack $w(manual) -fill both -expand 1
        } else {
            if {![info exists w(manual)]} {
                set top [toplevel .manual]
                wm title $top {hp manual}
                wm geometry $top 640x720
                set w(manual) [manual::create [ttk::frame $top.f]]
                pack $w(manual) -fill both -expand 1
                wm protocol $top WM_DELETE_WINDOW [list wm withdraw $top]
            }
            wm deiconify .manual
            raise .manual
        }
        manual::show $topic
    }

    # AndroWish: back to the calculator, panes in their original order
    proc close_manual {} {
        variable w
        pack forget $w(manual)
        pack_panes
        focus -force $w(entry)
    }

    # Window close: ask hp to quit (its exit reaches on_exited), with a
    # fallback in case it doesn't.
    proc quit {} {
        hp::quit
        after 200 exit
    }
}

if {![info exists ::hp_tk_nogui]} {
    gui::run
}
