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
# desktop nothing matches and it falls back to the hp next to this script.
#
# hp is launched as 'hp -v -np [args]': verbose (dump the whole stack after every
# command) with no prompt. Each dump is a run of newline-terminated register
# lines 't:'/'s:'/'z:'/'y:'/'x:', top-to-bottom, always ending with 'x:'. The
# protocol is therefore purely line-based: register lines accumulate and the
# 'x:' line completes a dump.
#
# Two namespaces, with a one-way dependency gui -> hp:
#   hp   talks to the exe: starts it, sends commands, parses its output. It
#        knows nothing about Tk; it reports what it reads by firing the
#        callbacks it was given in hp::start (stack / message / exited).
#   gui  owns every widget. It builds the window, turns user input into
#        hp::send calls and renders the events hp fires.
#
# Layout (portrait): a scrolling History transcript (top, expands), the live
# Stack (middle) and a single-line entry (bottom).
#
# Setting ::hp_tk_nogui before sourcing loads the namespaces without starting
# the GUI (used by test_hp_tk.tcl).

namespace eval hp {
    variable exe        {./hp}  ;# fallback path to the calculator
    variable script_dir [file dirname [file normalize [info script]]]
    variable chan       {}      ;# pipe channel to the child
    variable regbuf     {}      ;# stack register lines seen since the last 'x:'
    variable callbacks  {}      ;# dict event -> command prefix
    variable nregs      5       ;# hp's stack size, fixed at compile time

    # Locate the calculator executable. On AndroWish it is shipped as libhp.so
    # in the app's nativeLibraryDir, which Android places on LD_LIBRARY_PATH;
    # on the desktop use the hp beside this script, else the fallback.
    proc find_exe {} {
        variable exe
        variable script_dir
        if {[info exists ::env(LD_LIBRARY_PATH)]} {
            foreach dir [split $::env(LD_LIBRARY_PATH) :] {
                set cand [file join $dir libhp.so]
                if {[file exists $cand]} { return $cand }
            }
        }
        set cand [file join $script_dir hp]
        if {[file exists $cand]} { return $cand }
        return $exe
    }

    proc stack_size {} {
        variable nregs
        return $nregs
    }

    # Start the exe. cbs is a dict of command prefixes, invoked as
    #   stack   {regs}        a complete dump, register lines top-to-bottom
    #   message {text kind}   any other line; kind is error (hp's
    #                         '<cmd> ???' form) or info
    #   exited  {}            the exe has gone (quit or died)
    # exe_args are extra options for the exe (e.g. -comma), after its own.
    # Returns {} on success, else the error message.
    proc start {cbs {exe_args {}}} {
        variable chan
        variable callbacks $cbs
        variable regbuf {}
        set exe [find_exe]
        if {[catch {open "|[list $exe -v -np {*}$exe_args]" r+} err]} {
            set chan {}
            return "failed to start $exe: $err"
        }
        set chan $err
        fconfigure $chan -blocking 0 -buffering line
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
        set line [string trimright $line "\r"]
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

    proc run {} {
        variable w
        package require Tk
        build
        set err [hp::start [dict create \
            stack   gui::on_stack \
            message gui::on_message \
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
        $h_tw tag configure error -foreground red
        grid $h_tw -row 0 -column 0 -sticky nsew
        grid $h_sb -row 0 -column 1 -sticky ns
        grid columnconfigure $hf 0 -weight 1
        grid rowconfigure $hf 0 -weight 1

        # Classic entry, not ttk::entry: the SDLtk ttk theme on AndroWish ignores
        # -fieldbackground, so the pale-green field never appeared there. A plain
        # entry's -background is honoured on both the desktop and AndroWish.
        set cf   [ttk::frame .cmd]
        set cf_e [entry $cf.entry -background {#ccffcc} -relief sunken \
            -borderwidth 1]
        pack $cf_e -side left -fill x -expand 1

        # Portrait: History (scrollback) over Stack over command entry. The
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
        pack $cf -side bottom -fill x              -padx 8 -pady {2 16}
        pack $sf -side bottom -fill x              -padx 8 -pady 2
        pack $hf -side top -fill both -expand 1    -padx 8 -pady {4 2}

        bind $cf_e <Return> gui::submit
        wm protocol . WM_DELETE_WINDOW gui::quit
        array set w [list hist $h_tw stack $s_tw entry $cf_e]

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
        to_history "  → [string trim [string range [lindex $regs end] 2 end]]"
    }

    proc on_message {text kind} {
        to_history $text [expr {$kind eq {error} ? {error} : {}}]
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
        to_history ":: $cmd"
        clear_stack ;# the clear commands produce no dump to repaint it
        hp::send $cmd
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
