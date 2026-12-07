# kate: syntax Tcl/Tk;
# dragscroll: scroll a widget by dragging its content with Button-1, as on a
# touch screen: the content follows the finger, and a flick (a release while
# still moving) coasts to a stop. Works on any widget with xview/yview that
# takes 'scroll n pixels' (text, canvas).
#
#   dragscroll::attach w ?on?   on: auto (the default: only on a touch
#                               screen, i.e. AndroWish), 1 or 0
#   dragscroll::touch           true on a touch screen
#   dragscroll::dragging w      true while a drag on w is under way
#   dragscroll::stop w          end a flick early
#
# A press that moves no more than `threshold` pixels is still a tap, so
# bindings on the widget's own Button-1 (links, tags) keep working as long
# as they act on release and cancel themselves on motion past the same
# threshold. While attached, B1-Motion never reaches the widget's class
# bindings, so dragging no longer selects text.

package provide dragscroll 1.0

namespace eval dragscroll {
    variable threshold 8      ;# px a press may move and still be a tap
    variable tick      16     ;# ms between flick steps
    variable friction  0.95   ;# share of the speed kept at each step
    variable flickmin  0.3    ;# px/ms: a slower release just stops
    variable stopspeed 0.05   ;# px/ms: a flick ends below this
    variable recent    80     ;# ms: a release later than this after the
                              ;# last motion is a stop, not a flick
    variable state            ;# array: widget -> dict of the drag or flick
    array set state {}

    # The bindings are made on first use, so sourcing this needs no Tk
    proc Bind {} {
        if {[bind DragScroll] ne {}} return
        bind DragScroll <ButtonPress-1>   {dragscroll::press %W %x %y}
        bind DragScroll <B1-Motion>       {dragscroll::motion %W %x %y; break}
        bind DragScroll <ButtonRelease-1> {dragscroll::release %W}
        bind DragScroll <Destroy>         {dragscroll::forget %W}
    }

    proc touch {} {
        return [expr {[llength [info commands ::sdltk]] > 0}]
    }

    proc attach {w {on auto}} {
        if {$on eq "auto"} { set on [touch] }
        Bind
        set tags [lsearch -all -inline -not -exact [bindtags $w] DragScroll]
        if {$on} {
            # ahead of the class bindings, so motion can be kept from them
            set at [lsearch -exact $tags [winfo class $w]]
            if {$at < 0} { set at 1 }
            set tags [linsert $tags $at DragScroll]
        } else {
            forget $w
        }
        bindtags $w $tags
        return $on
    }

    proc attached {w} {
        return [expr {"DragScroll" in [bindtags $w]}]
    }

    proc dragging {w} {
        variable state
        return [expr {[info exists state($w)] && [dict get $state($w) drag]}]
    }

    # t, the time in ms, is for the tests; events use the clock
    proc press {w x y {t {}}} {
        variable state
        stop $w
        if {$t eq {}} { set t [clock milliseconds] }
        set state($w) [dict create x0 $x y0 $y x $x y $y t $t \
            vx 0.0 vy 0.0 drag 0 fx 0.0 fy 0.0 timer {}]
    }

    proc motion {w x y {t {}}} {
        variable state
        variable threshold
        if {![info exists state($w)]} return
        if {$t eq {}} { set t [clock milliseconds] }
        set s $state($w)
        if {![dict get $s drag]} {
            if {abs($x - [dict get $s x0]) <= $threshold
                    && abs($y - [dict get $s y0]) <= $threshold} return
            dict set s drag 1
        }
        set dx [expr {$x - [dict get $s x]}]
        set dy [expr {$y - [dict get $s y]}]
        set dt [expr {max(1, $t - [dict get $s t])}]
        # the speed, smoothed over the last few motions
        dict set s vx [expr {0.7 * $dx / $dt + 0.3 * [dict get $s vx]}]
        dict set s vy [expr {0.7 * $dy / $dt + 0.3 * [dict get $s vy]}]
        dict set s x $x
        dict set s y $y
        dict set s t $t
        set state($w) $s
        Scroll $w [expr {-$dx}] [expr {-$dy}]
    }

    proc release {w {t {}}} {
        variable state
        variable recent
        variable flickmin
        if {![info exists state($w)]} return
        if {$t eq {}} { set t [clock milliseconds] }
        set s $state($w)
        if {![dict get $s drag] || $t - [dict get $s t] > $recent
                || max(abs([dict get $s vx]), abs([dict get $s vy])) < $flickmin} {
            unset state($w)
            return
        }
        dict set s drag 0
        set state($w) $s
        coast $w
    }

    # One step of a flick: move on at the current speed, then slow down
    proc coast {w} {
        variable state
        variable tick
        variable friction
        variable stopspeed
        if {![info exists state($w)] || ![llength [info commands $w]]} return
        set s $state($w)
        set fx [expr {[dict get $s fx] - [dict get $s vx] * $tick}]
        set fy [expr {[dict get $s fy] - [dict get $s vy] * $tick}]
        set nx [expr {int($fx)}]
        set ny [expr {int($fy)}]
        set moved [Scroll $w $nx $ny]
        dict set s fx [expr {$fx - $nx}]
        dict set s fy [expr {$fy - $ny}]
        dict set s vx [expr {[dict get $s vx] * $friction}]
        dict set s vy [expr {[dict get $s vy] * $friction}]
        if {(!$moved && ($nx != 0 || $ny != 0))
                || max(abs([dict get $s vx]), abs([dict get $s vy])) < $stopspeed} {
            unset state($w)
            return
        }
        dict set s timer [after $tick [list dragscroll::coast $w]]
        set state($w) $s
    }

    proc stop {w} {
        variable state
        if {![info exists state($w)]} return
        after cancel [dict get $state($w) timer]
        unset state($w)
    }

    proc forget {w} {
        stop $w
    }

    # Scroll by whole pixels; true if the view moved
    proc Scroll {w dx dy} {
        set before [list [$w xview] [$w yview]]
        if {$dx != 0} { $w xview scroll $dx pixels }
        if {$dy != 0} { $w yview scroll $dy pixels }
        return [expr {[list [$w xview] [$w yview]] ne $before}]
    }
}
