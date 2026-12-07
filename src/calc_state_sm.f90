! As in calc_state.f90: gfortran and flang have the stack without its
! length parameter
#if (defined(__GFORTRAN__) || defined(__flang__)) && !defined(NO_PDT)
#   define NO_PDT
#endif
submodule (calc_state) calc_state_sm
    use hp_maths, only: r_cov
    use hp_units, only: quantity_t, Q_NOT_QUANTITY, parse_quantity, is_unit, &
                        convert_unit, convert_unit_c, unit_names, metric_names, &
                        is_real_literal
    use hp_program, only: step_t, step_kind, step_word, needs_label, &
                          STEP_CALC, STEP_LBL, STEP_GTO, STEP_GSB, STEP_RTN, STEP_STOP, &
                          STEP_SOLVE, STEP_INTEG, &
                          PC_NEXT, PC_SKIP, PC_JUMP, PC_CALL, PC_RETURN
    use hp_sys, only: input_waiting
    use hp_solve, only: solver_t, integrator_t
    use hp_matrix, only: matrix_power, matrix_det, matrix_solve, matrix_inverse, &
                         matrix_trace, matrix_norm
    use linalg, only: linalg_svd, linalg_svd_rank, linalg_svd_cond, linalg_pinv, &
                      linalg_eig, linalg_eigh, linalg_expm, linalg_ok, linalg_err_value
    implicit none

    ! 'at' waits for its operand as lbl, gto and gsb wait for a label; this
    ! stands with the STEP_ kinds in pending_ctl
    integer, parameter :: CTL_AT = -1

    ! In place of a memory's digit or a label's name: the one whose number
    ! is in the index memory
    character(*), parameter :: INDIRECT = '(i)'

    ! A live run looks for input every so many steps; pse waits this long
    integer(8), parameter :: LOOK_EVERY = 1024_8

    ! The most rows or columns a matrix can be made with by idn and zero
    integer, parameter :: MAT_MAX_DIM = 1000
    integer, parameter    :: PSE_MS     = 1000

contains

    ! ---- public API ---------------------------------------------------------

    module subroutine state_init()
        real(8), parameter :: ag = 9.80665d0    ! Acceleration due to gravity (g)
        real(8), parameter :: g  = 6.67430d-11  ! Gravitational constant (G)
        real(8), parameter :: e  = exp(1.0d0)   ! 'e'
        real(8), parameter :: c  = 2.99792458d8 ! Speed of light (m/s)

        call stack%set_legend(['x:','y:','z:','s:','t:'])
        degrees_mode = .true.
        complex_mode = .false.
        eps = 1.0d-14

        ! Constants
        call constants%set('g',ag)
        call constants%set('G',g)
        call constants%set('e',e)
        call constants%set('c',c)
        call constants%set('pi',pi)
        call constants%set('two_pi',2*pi)
        call constants%set('pi_over_2',pi/2)

        ! Decimal point unless asked (-comma / 'comma'): the locale is not consulted
        call set_decimal_comma(.false.)
        call rpn_s_init()
    end subroutine state_init

    module subroutine show_stack()
        call stack%print(veMode)
    end subroutine show_stack

    module subroutine report_after_arg()
        call end_pending_to()
        call end_pending_ctl()
        call send_listing()
        if (prog%recording) then
            call show_recording()
            return
        end if
        ! Do not print the stack at the end of a sequence - it's confusing
        if (in_sequence /= 2) then
            call stack%print(veMode)
        end if
    end subroutine report_after_arg

    module subroutine report_after_line()
        call end_pending_to()
        call end_pending_ctl()
        call send_listing()
        if (prog%recording) then
            call show_recording()
        else if (mat_skip > 0) then
            ! The rest of a matrix given up is not looked for on the next line
            call matrix_entry_over()
            call stack%print(veMode)
        else if (in_sequence == 1) then
            write(6,'(i0)') merge(merge(mat_count, mat_nrows, mat_flat), n_seq, mat_entry)
        else if (in_sequence == 2) then
            in_sequence = 0
        else
            call stack%print(veMode)
        end if
    end subroutine report_after_line

    module subroutine set_verbosity(level)
        integer, intent(in) :: level
        verbosity = level
    end subroutine set_verbosity

    module subroutine set_verbose_mode(on)
        logical, intent(in) :: on
        veMode = on
    end subroutine set_verbose_mode

    module subroutine set_complex_mode(on)
        logical, intent(in) :: on
        complex_mode = on
    end subroutine set_complex_mode

    module subroutine set_comma_mode(on)
        logical, intent(in) :: on
        call set_decimal_comma(on)
    end subroutine set_comma_mode

    module function is_verbose() result(r)
        logical :: r
        r = verbosity > 0
    end function is_verbose

    module subroutine set_interactive(on)
        logical, intent(in) :: on
        interactive = on
    end subroutine set_interactive

    module subroutine set_live(on)
        logical, intent(in) :: on
        live = on
    end subroutine set_live

    module subroutine set_listing(on)
        logical, intent(in) :: on
        listing = on
    end subroutine set_listing

    module subroutine help()
        write(6,'(/a)') 'Command Calculator'
        write(6,'(a/)') '=================='
        write(6,'(a)')  'Introduction'
        write(6,'(a/)') '------------'
        write(6,'(a)')  'This is a command-line calculator. It supports both real and complex modes, as well'
        write(6,'(a)')  'as degrees/radians selection and precision control. It can be run interactively or as an'
        write(6,'(a/)') 'expression parser.'
        write(6,'(a/)') '-------------------------------------------------------------------------------'
        write(6,'(a)')  'Command line options'
        write(6,'(a)')  '       -c : start in complex mode'
        write(6,'(a)')  '       -v : start in verbose mode (the stack is shown after every action)'
        write(6,'(a)')  '      -np : do not display a prompt'
        write(6,'(a)')  '   -comma : start in decimal-comma mode'
        write(6,'(a)')  '       -w : for the window: a line sent stops a running program, pse'
        write(6,'(a)')  '            pauses, and the program listing is sent as it changes'
        write(6,'(a/)') '       -d : display actions, useful for debugging'
        write(6,'(a/)') '-------------------------------------------------------------------------------'
        write(6,'(a)')  'Operators : + - * / ^ ^/x ^x ^2 ^/2 ^3 ^/3 ^*2 ^*10 || ! %'
        write(6,'(a)')  'Constants : pi e g G c two_pi pi_over_2'
        write(6,'(a)')  'Functions : sin cos tan asin acos atan sinh cosh tanh ln log log10 log2 len sq sqrt cb cbrt'
        write(6,'(a)')  '            sec csc cot asec acsc acot sech csch coth asech acsch acoth'
        write(6,'(a)')  '            (cosec acosec cosech acosech are aliases for the csc forms)'
        write(6,'(a)')  '            alog2 alog alog10 gamma ncr npr rem int nint'
        write(6,'(a)')  '            W (LambertW function) if -1/e < x < 0 W0 is placed in the x and W-1 in y'
        write(6,'(a)')  ' Controls : fix[0-9] clx cl cla ss'
        write(6,'(a)')  '    Modes : real complex verbose terse degrees radians point comma'
        write(6,'(a)')  '            (complex mode trig always uses radians)'
        write(6,'(a)')  '            (comma mode: 2,5  (1,5;2)  { 1,5;2 3;4 } and the same on output)'
        write(6,'(a)')  ' Memories : n=0...9  st<n> sw<n> rc<n> cl<n> m<n>+ m<n>- m<n>* m<n>/ msh'
        write(6,'(a)')  '            n=i is the index memory; n=(i) the memory whose number is in it'
        write(6,'(a)')  '  Complex : ri _ || to_pol to_cart'
        write(6,'(a)')  '  Actions : 1/ -- R r ? > < split drop'
        write(6,'(a)')  '    Units : '//unit_names()
        write(6,'(a)')  '            imperial -> m kg L ha °C, e.g. 5''11" 7st5lb 98.6°F or 72 in'
        write(6,'(a)')  '            to <unit> (or → <unit>) sets the metric unit for its kind: '//metric_names()
        write(6,'(a)')  '            a unit after a quantity sets it once: 9.4"cm 9.4"→cm 72 incm'
        write(6,'(a)')  ' Matrices : [ [1 2] [3 4] ] is one value, [ 1 2 3 ] a row; T transposes, dim gives rows and columns'
        write(6,'(a)')  '            H (or †) is the Hermitian conjugate, the transpose conjugated'
        write(6,'(a)')  '            <n> idn  identity; <rows> <cols> zero; + - * -- _ work on matrices,'
        write(6,'(a)')  '            a number scales one with * and /; <n> ^x is a power'
        write(6,'(a)')  '            sq cb sqrt cbrt exp ln log2 log10 alog2 alog10 ^x ^/x  of a square matrix'
        write(6,'(a)')  '            sin cos tan sinh cosh tanh, their inverses and the rest  of a square matrix'
        write(6,'(a)')  '            1/ inverts; B A / solves A X = B, or fits it; det tr norm give a number'
        write(6,'(a)')  '            A <row> <col> get  an element; A <value> <row> <col> put  sets one'
        write(6,'(a)')  '            sv  singular values; svd  U S V with A = U S V^H; rank cond pinv'
        write(6,'(a)')  '            nullity  columns less the rank; null  the null space, as columns'
        write(6,'(a)')  '            ev  eigenvalues; eig  V D with A V = V D'
        write(6,'(a)')  '    Stats : { x1 x2 ... } { x1,y1 x2,y2 ... }'
        write(6,'(a)')  '            n ux sx mx lqx uqx uy sy my lqy uqy a b cov corr'
        write(6,'(a)')  ' Programs : prgm ... prgm records; lbl <name> gto <name> gsb <name> rtn stop'
        write(6,'(a)')  '            <name> or gsb <name> runs; cont carries on; list clp'
        write(6,'(a)')  '            tests skip the next step when false: x=0 x!=0 x<0 x>0 x<=0 x>=0'
        write(6,'(a)')  '            x=y x!=y x<y x>y x<=y x>=y'
        write(6,'(a)')  '            flags sf<n> cf<n> fs?<n> fc?<n>; counters in memory n: isg<n> dse<n>'
        write(6,'(a)')  '            gto (i) gsb (i) go to the label whose number is in the index memory'
        write(6,'(a)')  '            solve <name>: a root of the function at lbl <name>, two guesses in y x'
        write(6,'(a)')  '            integ <name>: its integral from y to x'
        write(6,'(a)')  '            pse shows the stack; sst bst step; recording: at <step|name> del'
        write(6,'(a)')  '            in a terminal or the window any line stops a running program'
        write(6,'(a)')  '    Quits : = q'
        write(6,'(a/)') '   Manual : MANUAL.md; in the window ?? or ?topic, e.g. ?units ?functions-trig-tan'
        write(6,'(a/)') '-------------------------------------------------------------------------------'
        write(6,'(a)')  'Examples'
        write(6,'(a)')  '--------'
        write(6,'(4x,a)')  'hp "fix2 18 2 - 8 2 / * ="                    -> 64.00'
        write(6,'(4x,a)')  'hp "2 -- complex sqrt ="                      -> (0.000000,-1.414214)'
        write(6,'(4x,a/)') 'hp -c "radians (1,pi_over_2)p ^ * degrees ="  -> (1.000000,180.000000) p'

    end subroutine help

    ! One token of input. While recording, it becomes a step of the program
    ! instead of being applied. Otherwise the words that concern the program
    ! itself are dealt with here and everything else is the calculator's
    ! (apply_calc); a token that turns out to name a label runs it.
    module subroutine apply_command(command, ok)
        character(*), intent(in) :: command
        logical, intent(out)     :: ok
        integer :: kind, stat

        ok = .true.
        if (len_trim(command) == 0) return

        ! A unit after 'to' and a value inside { } or [ ] are the calculator's data
        ! (sst still steps when a step has left a sequence or a matrix open)
        if (.not. prog%recording .and. (pending_to .or. (in_sequence == 1 .and. command /= 'sst'))) then
            call apply_calc(command, ok)
            return
        end if

        ! The label that 'lbl', 'gto' or 'gsb' was waiting for, or the place
        ! that 'at' was
        if (pending_ctl /= 0) then
            select case (command)
            case ('=', 'q', 'quit')
                call end_pending_ctl()
            case default
                kind = pending_ctl
                pending_ctl = 0
                call apply_control(kind, command, ok)
                return
            end select
        end if

        ! Never recorded: they act in either mode
        select case (command)
        case ('prgm')
            prog%recording = .not. prog%recording
            call prog%move(prog%size(), stat)
            return
        case ('list')
            call list_program()
            return
        case ('clp')
            call prog%clear()
            return
        case ('at')
            pending_ctl = CTL_AT
            return
        case ('del')
            call delete_step()
            return
        case ('sst', 'bst')
            call single_step(command, ok)
            return
        end select

        kind = step_kind(command)
        if (prog%recording) then
            select case (command)
            case ('=', 'q', 'quit')
                ok = .false.
            case default
                if (needs_label(kind)) then
                    pending_ctl = kind
                else
                    call record_step(kind, command)
                end if
            end select
            return
        end if

        if (needs_label(kind)) then
            pending_ctl = kind
        else if (kind == STEP_RTN) then
            call prog%reset()
        else if (kind == STEP_STOP) then
            continue
        else if (command == 'cont') then
            if (prog%size() == 0) then
                call report_error('cont ??? no program')
            else
                if (prog%pc() == 0) call prog%start(1)
                call run_program(ok)
            end if
        else
            call clear_latches()
            call apply_calc(command, ok)
            if (allocated(call_label)) then
                call prog%start(prog%find(call_label))
                call run_program(ok)
            end if
            call clear_latches()
        end if
    end subroutine apply_command

    ! A word and its label ('lbl name', 'gto name', 'gsb name', 'solve name',
    ! 'integ name'), recorded or from the keyboard, or 'at place'
    subroutine apply_control(kind, name, ok)
        integer, intent(in)      :: kind
        character(*), intent(in) :: name
        logical, intent(out)     :: ok
        integer :: line
        logical :: good

        ok = .true.
        if (kind == CTL_AT) then
            call move_pointer(name)
            return
        end if
        if (kind == STEP_LBL .and. name == INDIRECT) then
            call report_error('lbl '//name//' ??? not a label name')
            return
        end if
        if (prog%recording) then
            call record_step(kind, name)
            return
        end if
        if (kind == STEP_LBL) then
            call report_error('lbl '//name//' ??? only when recording')
            return
        end if
        if (kind == STEP_SOLVE .or. kind == STEP_INTEG) then
            call apply_solver(kind, name, ok, good)
            if (halt_request) write(6,'(a)') 'stopped in '//control_word(kind)//' '//name
            halt_request = .false.
            return
        end if
        line = prog%find(label_named(name))
        if (line == 0) then
            call report_error(no_such_label(kind, name))
        else
            call prog%start(line)
            if (kind == STEP_GSB) call run_program(ok)
        end if
    end subroutine apply_control

    pure function control_word(kind) result(w)
        integer, intent(in) :: kind
        character(len=:), allocatable :: w
        if (kind == CTL_AT) then
            w = 'at'
        else
            w = step_word(kind)
        end if
    end function control_word

    ! 'solve name' and 'integ name': a root, or the integral, of the
    ! function that the program computes from the label. y and x are the two
    ! guesses, or the limits. hp_solve asks for the function where it wants
    ! it and call_function runs the program there. If anything goes wrong
    ! the stack is put back as it was and `good` is false; whatever went
    ! wrong inside the function has been reported already.
    recursive subroutine apply_solver(kind, name, ok, good)
        integer, intent(in)      :: kind
        character(*), intent(in) :: name
        logical, intent(out)     :: ok, good
#ifdef NO_PDT
        type(stack_t)        :: saved
#else
        type(stack_t(5))     :: saved
#endif
        type(solver_t)       :: root
        type(integrator_t)   :: area
        character(len=:), allocatable :: what
        complex(8) :: w1, w2
        real(8)    :: fx
        integer    :: line
        type(rpn_t) :: gone

        ok   = .true.
        good = .false.
        what = control_word(kind)//' '//name
        line = prog%find(label_named(name))
        if (line == 0) then
            call report_error(no_such_label(kind, name))
            return
        end if
        if (.not. require_operands(2, what)) return
        w1 = cartesian_value(stack%peek(2))
        w2 = cartesian_value(stack%peek(1))
        saved = stack

        good = .true.
        if (kind == STEP_SOLVE) then
            call root%start(w1%re, w2%re)
            do
                if (root%finished()) exit
                call call_function(what, line, root%x(), fx, ok, good)
                if (.not. good) exit
                call root%put(fx)
            end do
        else
            call area%start(w1%re, w2%re)
            do
                if (area%finished()) exit
                call call_function(what, line, area%x(), fx, ok, good)
                if (.not. good) exit
                call area%put(fx)
            end do
        end if

        stack = saved
        if (.not. good) return
        if (kind == STEP_SOLVE) then
            good = root%found()
            if (.not. good) then
                call report_error(what//' ??? no root')
                return
            end if
        else
            good = area%converged()
            if (.not. good) then
                call report_error(what//' ??? did not converge')
                return
            end if
        end if
        gone = stack%pop()
        gone = stack%pop()
        if (kind == STEP_SOLVE) then
            call stack%push(cmplx(root%value(), 0, 8))
            call stack%push(cmplx(root%previous(), 0, 8))
            call stack%push(cmplx(root%root(), 0, 8))
        else
            call stack%push(cmplx(area%error(), 0, 8))
            call stack%push(cmplx(area%value(), 0, 8))
        end if
    end subroutine apply_solver

    ! The function at a label, for solve and integ: the stack is filled
    ! with x, the program is run from the label to its return, and what it
    ! leaves in x is the value. The program counter and the calls pending
    ! are left as they were found.
    recursive subroutine call_function(what, line, x, fx, ok, good)
        character(*), intent(in) :: what
        integer, intent(in)      :: line
        real(8), intent(in)      :: x
        real(8), intent(out)     :: fx
        logical, intent(out)     :: ok, good
        complex(8) :: w
        type(rpn_t) :: top
        integer    :: pc0, depth0, i, stat

        fx = 0
        call stack%clear()
        do i = 1, stack%ssize
            call stack%push(cmplx(x, 0, 8))
        end do
        pc0    = prog%pc()
        depth0 = prog%depth()
        call prog%advance(PC_JUMP, line, stat)
        fn_depth = fn_depth + 1
        call run_program(ok, base=depth0)
        fn_depth = fn_depth - 1
        good = fn_returned .and. ok
        call prog%unwind(depth0, pc0)
        if (.not. good) return

        good = stack%get_size() >= 1
        if (good) then
            top = stack%peek(1)
            w = cartesian_value(top)
            good = abs(w%re) <= huge(w%re) .and. .not. top%is_matrix()
            if (good) good = w%im == 0
        end if
        if (good) then
            fx = w%re
        else
            call report_error(what//' ??? needs a real value')
        end if
    end subroutine call_function

    subroutine record_step(kind, text)
        integer, intent(in)      :: kind
        character(*), intent(in) :: text
        integer :: stat
        call prog%record(kind, text, stat)
        if (stat /= 0) call report_error('lbl '//text//' ??? label exists')
    end subroutine record_step

    ! End of a line or argument: 'lbl', 'gto' or 'gsb' with nothing after it
    subroutine end_pending_ctl()
        if (pending_ctl == 0) return
        if (pending_ctl == CTL_AT) then
            call report_error('at ??? needs a step or a label')
        else
            call report_error(control_word(pending_ctl)//' ??? needs a label')
        end if
        pending_ctl = 0
    end subroutine end_pending_ctl

    ! 'at place': the edit pointer to a step number or, failing that, to a
    ! label
    subroutine move_pointer(place)
        character(*), intent(in) :: place
        integer :: line, stat, ios

        if (.not. prog%recording) then
            call report_error('at '//place//' ??? only when recording')
            return
        end if
        if (verify(place, '0123456789') == 0 .and. len(place) <= 9) then
            read(place, *, iostat=ios) line
            call prog%move(line, stat)
            if (ios /= 0 .or. stat /= 0) call report_error('at '//place//' ??? no such step')
        else
            line = prog%find(place)
            if (line == 0) then
                call report_error('at '//place//' ??? no such label')
            else
                call prog%move(line, stat)
            end if
        end if
    end subroutine move_pointer

    ! 'del': the step at the edit pointer goes
    subroutine delete_step()
        integer :: stat
        if (.not. prog%recording) then
            call report_error('del ??? only when recording')
            return
        end if
        call prog%delete(stat)
        if (stat /= 0) call report_error('del ??? no step')
    end subroutine delete_step

    ! 'sst' and 'bst'. While recording they move the edit pointer, stopping
    ! at either end. Otherwise sst applies the current step and bst moves
    ! back one without applying anything; both show the step concerned.
    subroutine single_step(command, ok)
        character(*), intent(in) :: command
        logical, intent(out)     :: ok
        integer :: stat

        ok = .true.
        if (prog%recording) then
            call prog%move(prog%at() + merge(1, -1, command == 'sst'), stat)
        else if (prog%size() == 0) then
            call report_error(command//' ??? no program')
        else if (command == 'sst') then
            if (prog%pc() == 0) call prog%start(1)
            write(6,'(a)') 'step '//prog%line(prog%pc())
            call run_program(ok, single=.true.)
        else
            call prog%back()
            if (prog%pc() == 0) then
                write(6,'(a)') 'step 000'
            else
                write(6,'(a)') 'step '//prog%line(prog%pc())
            end if
        end if
    end subroutine single_step

    ! While recording, the step at the edit pointer stands in for the stack
    subroutine show_recording()
        if (prog%at() == 0) then
            write(6,'(a)') 'prgm 000'
        else
            write(6,'(a)') 'prgm '//prog%line(prog%at())
        end if
    end subroutine show_recording

    ! While recording, the step at the edit pointer is marked
    subroutine list_program()
        integer :: i
        if (prog%size() == 0) then
            write(6,'(a)') 'no program'
            return
        end if
        if (prog%recording) then
            do i = 1, prog%size()
                write(6,'(a)') merge('>', ' ', i == prog%at())//prog%line(i)
            end do
        else
            do i = 1, prog%size()
                write(6,'(a)') prog%line(i)
            end do
        end if
    end subroutine list_program

    ! For the window (-w): the program as `list` shows it, each line after
    ! an @, between '@begin rec' or '@begin run' and '@end'. The mark is on
    ! the edit pointer's step while recording and otherwise on the step a
    ! stopped program stands at. Sent only when it differs from the last.
    subroutine send_listing()
        integer :: i, mark, now(3)

        if (.not. listing) return
        mark = merge(prog%at(), prog%pc(), prog%recording)
        now = [prog%changes(), mark, merge(1, 0, prog%recording)]
        if (all(now == listed)) return
        listed = now
        write(6,'(a)') '@begin '//merge('rec', 'run', prog%recording)
        do i = 1, prog%size()
            write(6,'(a)') '@'//merge('>', ' ', i == mark)//prog%line(i)
        end do
        write(6,'(a)') '@end'
    end subroutine send_listing

    subroutine clear_latches()
        err_flag  = .false.
        skip_next = .false.
        if (allocated(call_label)) deallocate(call_label)
    end subroutine clear_latches

    ! Every ??? report comes through here, so a running program knows that
    ! its step failed
    subroutine report_error(text)
        character(*), intent(in) :: text
        write(6,'(a)') text
        err_flag = .true.
    end subroutine report_error

    ! Run from the current step until the program ends, stops or fails. A
    ! calculator step is applied exactly as live input is, then the latches
    ! it left say how to move on. After a failure the program stands at the
    ! step that failed. With `single`, one step only (sst). In a live
    ! session a line of input stops a free run before its next step; the
    ! line is still there to be read, and 'cont' carries on.
    !
    ! With `base`, the run is the function of a solve or an integ: it ends
    ! at the return that finds only `base` calls pending, and fn_returned
    ! says whether it got there. Such a run may be inside another.
    recursive subroutine run_program(ok, single, base)
        logical, intent(out) :: ok
        logical, intent(in), optional :: single
        integer, intent(in), optional :: base
        integer(8), parameter :: step_limit = 10000000_8
        integer(8)   :: count
        type(step_t) :: s
        integer      :: mode, target, stat, floor
        logical      :: was_running, returned, good

        ok = .true.
        count = 0
        returned = .false.
        floor = -1
        if (present(base)) floor = base
        was_running = running
        running = live .and. .not. present(single)
        if (floor < 0) halt_request = .false.
        steps: do
            if (prog%pc() == 0) exit steps
            count = count + 1
            if (count > step_limit) then
                call stopped('run ??? step limit')
                exit steps
            end if
            steps_run = steps_run + 1
            if (running) then
                if (mod(steps_run, LOOK_EVERY) == 0) then
                    if (.not. halt_request) halt_request = input_waiting(0)
                end if
                if (halt_request) then
                    call stopped('')
                    exit steps
                end if
            end if
            s = prog%step(prog%pc())
            mode = PC_NEXT
            target = 0
            select case (s%kind)
            case (STEP_CALC)
                call clear_latches()
                call apply_calc(s%text, ok)
                if (.not. ok) exit steps
                if (err_flag) then
                    call stopped('')
                    exit steps
                end if
                if (allocated(call_label)) then
                    mode = PC_CALL
                    target = prog%find(call_label)
                else if (skip_next) then
                    mode = PC_SKIP
                end if
            case (STEP_GTO, STEP_GSB)
                mode = merge(PC_JUMP, PC_CALL, s%kind == STEP_GTO)
                target = prog%find(label_named(s%text))
                if (target == 0) then
                    call stopped(no_such_label(s%kind, s%text))
                    exit steps
                end if
            case (STEP_SOLVE, STEP_INTEG)
                call apply_solver(s%kind, s%text, ok, good)
                if (.not. ok) exit steps
                if (.not. good) then
                    call stopped('')
                    exit steps
                end if
            case (STEP_RTN)
                if (prog%depth() == floor) then
                    returned = .true.
                    exit steps
                end if
                mode = PC_RETURN
            case (STEP_STOP)
                if (floor >= 0) then
                    call stopped('stop ??? inside solve or integ')
                    exit steps
                end if
                call prog%advance(PC_NEXT, 0, stat)
                exit steps
            end select
            call prog%advance(mode, target, stat)
            if (stat /= 0) then
                call stopped(trim(s%text)//' ??? too many calls pending')
                exit steps
            end if
            if (present(single)) exit steps
        end do steps
        running = was_running
        if (floor < 0) halt_request = .false.
        call clear_latches()
        fn_returned = returned
    end subroutine run_program

    ! Report why the program stopped (if not already reported) and where.
    ! Inside the function of a solve or an integ only why: the program will
    ! stand at the solve or integ step, and that is reported from there.
    subroutine stopped(reason)
        character(*), intent(in) :: reason
        if (len(reason) > 0) call report_error(reason)
        if (fn_depth == 0) write(6,'(a)') 'stopped at step '//prog%line(prog%pc())
    end subroutine stopped

    ! The calculator proper: one token applied to the stack and the modes
    subroutine apply_calc(command, ok)
        use, intrinsic :: ieee_arithmetic
        character(*), intent(in) :: command
        logical, intent(out)     :: ok

        real(8)                 :: r, im
        complex(8)              :: z
        real(8), allocatable    :: tmp_seq(:)
        complex(8), allocatable :: elems(:,:)
        type(rpn_t)             :: us, zs
        integer                 :: m, idx, i
        logical                 :: taken
        integer, parameter      :: mem_block_size = 10

        real(8)                 :: x

        ok = .true.
        if (len_trim(command) == 0) then
            return
        end if

        if (verbosity > 0) then
            write(*,'(a)') 'Applying: '//command
        end if

        ! 'to' / '→' takes the next token as the metric unit to convert to;
        ! before '=' or 'q' it is a bare 'to', and those still act
        if (pending_to) then
            select case (command)
            case ('=', 'q', 'quit')
                call end_pending_to()
            case default
                pending_to = .false.
                call set_to(command)
                return
            end select
        end if

        if (in_sequence == 1) then
            if (mat_entry) then
                call matrix_token(command, taken)
                if (taken) return
            end if
        end if
        if (in_sequence == 1) then
            if (n_seq == 0 .and. command == '{') then
                ! How a matrix used to be entered: say so and pass it over
                call report_error('{ ??? a matrix is entered as [ [1 2] [3 4] ]')
                complex_mode = tmp_cmode
                mat_entry    = .true.
                mat_skip     = 2
                return
            end if
            if (n_seq == 0) call stats%clear()
            if (command == '}') then
                in_sequence = 2
                complex_mode = tmp_cmode
                call calculate_stats

            else
                ! All elements must be the same so either all x or all x,y
                ! (x;y in comma mode)
                idx = index(command,value_separator())
                if (n_seq == 0) then
                    seq_is_x = (idx == 0)
                end if
                if (seq_is_x .neqv. (idx == 0)) then
                    goto 901
                end if
                if (seq_is_x) then
                    if (.not. read_number(command, r)) goto 901
                    im = 0
                else
                    ! a pair is exactly  x,y  -- reject a second separator or a missing half
                    if (index(command(idx+1:),value_separator()) /= 0) goto 901
                    if (.not. read_number(command(1:idx-1), r)) goto 901
                    if (.not. read_number(command(idx+1:), im)) goto 901
                end if
                ! Initial allocation
                if (n_seq == 0 .and. .not. allocated(x_seq)) then
                    allocate(x_seq(mem_block_size))
                    if (.not. seq_is_x) then
                        allocate(y_seq(mem_block_size))
                    end if
                end if

                if (n_seq == size(x_seq)) then
                    ! Expand array
                    allocate(tmp_seq(n_seq + mem_block_size))
                    tmp_seq(1:n_seq) = x_seq
                    call move_alloc(tmp_seq, x_seq)
                    if (.not. seq_is_x) then
                        allocate(tmp_seq(n_seq + mem_block_size))
                        tmp_seq(1:n_seq) = y_seq
                        call move_alloc(tmp_seq, y_seq)
                   end if
                end if
                n_seq = n_seq + 1
                x_seq(n_seq) = r
                if (.not. seq_is_x) then
                    y_seq(n_seq) = im
                end if
                if (verbosity > 0) then
                    print *,x_seq(1:n_seq)
                end if
            end if
            return
        end if

        select case(command)

        case('q','quit')
           ok = .false.
           return

        case('=')
           ok = .false.
           return

        case ('ss')
            call stack%print(.true.)

        case('{')
            ! Start sequence
            in_sequence = 1
            n_seq = 0
            ! Fresh arrays per sequence: an x-only sequence must not inherit a
            ! missing/short y_seq from an earlier pair sequence (or vice versa)
            if (allocated(x_seq)) deallocate(x_seq)
            if (allocated(y_seq)) deallocate(y_seq)
            tmp_cmode = complex_mode
            complex_mode = .false.

        case('[')
            call matrix_begin()

        case('--')
            if (matrix_unary('-', command)) return
            call invoke_unary(chs_fr, command)

        case('^')
            if (.not. require_operands(1, command, matrix_ok=.true.)) return
            call stack%push(stack%peek(1))

        case('T')
            if (.not. require_matrix(command)) return
            zs = stack%peek(1)
            call zs%set_matrix(transpose(zs%get_matrix()))
            call stack%set(zs)

        case('dim')
            if (.not. require_matrix(command)) return
            zs = stack%peek(1)
            call stack%push(cmplx(zs%rows(), 0, 8))
            call stack%push(cmplx(zs%cols(), 0, 8))

        case('get')
            ! A row col get: the element in x, the matrix kept in y
            if (.not. require_operands(3, command, matrix_ok=.true.)) return
            zs = stack%peek(3)
            if (.not. zs%is_matrix()) then
                call report_error(command//' ??? needs a matrix')
                return
            end if
            if (.not. element_index(stack%peek(2), zs%rows(), command, m)) return
            if (.not. element_index(stack%peek(1), zs%cols(), command, idx)) return
            elems = zs%get_matrix()
            us = stack%pop()
            us = stack%pop()
            call stack%push(elems(m, idx))

        case('put')
            ! A value row col put: the matrix with that element changed
            if (.not. require_operands(4, command, matrix_ok=.true.)) return
            zs = stack%peek(4)
            if (.not. zs%is_matrix()) then
                call report_error(command//' ??? needs a matrix')
                return
            end if
            us = stack%peek(3)
            if (us%is_matrix()) then
                call report_error(command//' ??? not for a matrix')
                return
            end if
            if (.not. element_index(stack%peek(2), zs%rows(), command, m)) return
            if (.not. element_index(stack%peek(1), zs%cols(), command, idx)) return
            elems = zs%get_matrix()
            elems(m, idx) = cartesian_value(us)
            call zs%set_matrix(elems)
            us = stack%pop()
            us = stack%pop()
            us = stack%pop()
            call stack%set(zs)

        case('det', 'tr')
            if (.not. require_matrix(command)) return
            zs = stack%peek(1)
            if (zs%rows() /= zs%cols()) then
                call report_error(command//' ??? needs a square matrix')
                return
            end if
            if (command == 'det') then
                z = matrix_det(zs%get_matrix())
            else
                z = matrix_trace(zs%get_matrix())
            end if
            zs = stack%pop()
            call stack%push(z)

        case('norm')
            if (.not. require_matrix(command)) return
            zs = stack%pop()
            call stack%push(cmplx(matrix_norm(zs%get_matrix()), 0, 8))

        case('sv', 'svd', 'rank', 'nullity', 'null', 'cond', 'pinv')
            call singular_values(command)

        case('ev', 'eig')
            call eigen_values(command)

        case('idn')
            if (.not. require_operands(1, command)) return
            if (.not. matrix_size(stack%peek(1), command, m)) return
            call zs%set_matrix(identity(m))
            call stack%set(zs)

        case('zero')
            if (.not. require_operands(2, command)) return
            if (.not. matrix_size(stack%peek(2), command, m)) return
            if (.not. matrix_size(stack%peek(1), command, idx)) return
            zs = stack%pop()
            call zs%set_matrix(reshape([(cmplx(0, 0, 8), i = 1, m*idx)], [m, idx]))
            call stack%set(zs)

        case('+')
            if (matrix_binary('+', command)) return
            call invoke_binary(add_fr, command)

        case('-','−')
            if (matrix_binary('-', command)) return
            call invoke_binary(subtract_fr, command)

        case('*','×')
            if (matrix_binary('*', command)) return
            call invoke_binary(multiply_fr, command)

        case('/','÷','∕')
            if (matrix_binary('/', command)) return
            if (.not. require_operands(2, command)) return
            if (divisor_is_zero(command)) return
            call invoke_binary(divide_fr, command)

        case('^x')
            if (matrix_binary('^', command)) return
            call invoke_binary(power_fr, command)

        case('^/x')
            if (matrix_binary('r', command)) return
            ! Only raising to a real power is supported
            zs = stack%peek(1)
            if (zs%is_real()) then
                call invoke_binary(root_fr, command)
            else
                goto 901
            end if

        case('>')
            call invoke_unary(next_root_fr, command)

        case('<')
            call invoke_unary(previous_root_fr, command)

        case('%')
            call invoke_binary(percent_fr, command)

        case('xy','XY')
           if (.not. require_operands(2, command, matrix_ok=.true.)) return
           call stack%swap

        case('R')
           call stack%rotate_down

        case('r')
           call stack%rotate_up

        case('CLA','cla')
            call stack%clear
            mem = rpn_t()
            flags = .false.
            call stats%clear

        case('CL','cl')
            call stack%clear


        case('CLX','clx')
           call stack%set(rpn_t())

        case('_')
            if (matrix_unary('_', command)) return
            if (complex_mode) then
                call invoke_unary(conj_fr, command)
            endif

        case('†','H')
            ! The Hermitian conjugate; of a number, its conjugate
            if (matrix_unary('H', command)) return
            if (complex_mode) then
                call invoke_unary(conj_fr, command)
            endif

        case('len','||')
            if (complex_mode) then
                call invoke_unary(len_fr, command)
                ! Length is always reported as (x,0) and marked is_cartesian
                zs = stack%peek(1)
                call zs%set_value(is_cartesian=.true.)
                call stack%set(zs,1)
            else
                call invoke_binary(hypot_fr, command)
            end if

        case('split')
            if (.not. require_operands(1, command)) return
            if (.not. complex_mode) then
                zs = stack%pop()
                z = zs%get_value()
                x = z%re
                if (x > 0) then
                    r = floor(x)
                else
                    r = ceiling(x)
                end if
                im = x - r
                call stack%push(im)
                call stack%push(r)
            end if

        case('int')
            if (.not. require_operands(1, command)) return
            if (.not. complex_mode) then
                zs = stack%peek(1)
                z = zs%get_value()
                x = z%re
                if (x > 0) then
                    r = floor(x)
                else
                    r = ceiling(x)
                end if
                call zs%set_value(cmplx(r,0,8))
                call stack%set(zs,1)
            end if

        case('nint')
            if (.not. require_operands(1, command)) return
            if (.not. complex_mode) then
                zs = stack%peek(1)
                z = zs%get_value()
                x = z%re
                ! Nearest integer, an exact .5 tie rounding to the even neighbour
                r = nint(x)
                if (abs(x - aint(x)) == 0.5d0 .and. mod(abs(r),2.0d0) == 1) then
                    r = r - sign(1.0d0,r)
                end if
                call zs%set_value(cmplx(r,0,8))
                call stack%set(zs,1)
            end if

        case('rem')
            if (.not. require_operands(1, command)) return
            if (.not. complex_mode) then
                zs = stack%peek(1)
                z = zs%get_value()
                x = z%re
                if (x > 0) then
                    r = floor(x)
                else
                    r = ceiling(x)
                end if
                im = x - r
                call zs%set_value(cmplx(im,0,8))
                call stack%set(zs,1)
            end if

        case('drop')
           if (.not. require_operands(1, command, matrix_ok=.true.)) return
           zs = stack%pop()

        case('ri')
           ! Swap real and imaginary parts
            if (complex_mode) then
                call invoke_unary(swap_real_imaginary_fr, command)
            end if

        case('to_pol')
            ! Convert x + iy to r + i theta
            if (complex_mode) then
                if (.not. require_operands(1, command)) return
                zs = stack%peek(1)
                call stack%set(to_polar(zs))
            end if

        case('to_cart')
            ! Convert (r,theta) to (x,y)
            if (complex_mode) then
                if (.not. require_operands(1, command)) return
                zs = stack%peek(1)
                call stack%set(to_cartesian(zs))
            end if

        case('1/')
            if (matrix_unary('/', command)) return
            if (.not. require_operands(1, command)) return
            if (divisor_is_zero(command)) return
            call invoke_unary(reciprocal_fr, command)

        case('^2','sq')
            call invoke_unary(power_2_fr, command)

        case('^/2','sqrt','√')
            call invoke_unary(sqrt_fr, command)

        case('^3','cb')
            call invoke_unary(power_3_fr, command)

        case('^/3','cbrt')
            call invoke_unary(cbrt_fr, command)

        case('^*2','alog2')
            call invoke_unary(exp_2_fr, command)

        case('^*10','alog10')
            call invoke_unary(exp_10_fr, command)

        case('exp','alog')
            call invoke_unary(exp_e_fr, command)

        case('ln','log')
            call invoke_unary(ln_fr, command)

        case('log2')
            call invoke_unary(log2_fr, command)

        case('log10')
            call invoke_unary(lg_fr, command)

        case('sinh')
            call invoke_unary(hsine_fr, command)

        case('cosh')
            call invoke_unary(hcosine_fr, command)

        case('tanh')
            call invoke_unary(htangent_fr, command)

        case('sin')
            call invoke_unary(sine_fr, command)

        case('cos')
            call invoke_unary(cosine_fr, command)

        case('tan')
            call invoke_unary(tangent_fr, command)

        case('asin')
            call invoke_unary(asine_fr, command)

        case('asinh')
            call invoke_unary(ahsine_fr, command)

        case('acos')
            call invoke_unary(acosine_fr, command)

        case('acosh')
            call invoke_unary(ahcosine_fr, command)

        case('atan')
            call invoke_unary(atangent_fr, command)

        case('atanh')
            call invoke_unary(ahtangent_fr, command)

        case('sec')
            call invoke_unary(secant_fr, command)

        case('csc','cosec')
            call invoke_unary(cosecant_fr, command)

        case('cot')
            call invoke_unary(cotangent_fr, command)

        case('sech')
            call invoke_unary(hsecant_fr, command)

        case('csch','cosech')
            call invoke_unary(hcosecant_fr, command)

        case('coth')
            call invoke_unary(hcotangent_fr, command)

        case('asec')
            call invoke_unary(asecant_fr, command)

        case('acsc','acosec')
            call invoke_unary(acosecant_fr, command)

        case('acot')
            call invoke_unary(acotangent_fr, command)

        case('asech')
            call invoke_unary(ahsecant_fr, command)

        case('acsch','acosech')
            call invoke_unary(ahcosecant_fr, command)

        case('acoth')
            call invoke_unary(ahcotangent_fr, command)

        case('atan2')
            call invoke_binary(atangent2_fr, command)

        case('gamma')
            call invoke_unary(gamma_fr, command)

        case('W')
            ! Can be two results so need to do something special have_expression
            block
                real(8), allocatable :: r(:)
                complex(8) :: cv
                if (.not. require_operands(1, command)) return
                if (.not. complex_mode) then
                    zs = stack%peek(1)
                    cv = zs%get_value()
                    if (abs(cv%re + exp(-1.0d0)) < 1.0d-8) then
                        call zs%set_value(cmplx(-1.0d0,0,8))
                        call stack%set(zs,1)
                    else if (abs(cv%re) < 1.0d-9) then
                        call zs%set_value(cmplx(0.0d0,0,8))
                        call stack%set(zs,1)
                    else if (cv%re > -exp(-1.0d0)) then
                        r = w_fr(zs)
                        if (size(r) == 2) then
                            ! Second root to y via a real push so the stack
                            ! count includes it, first root replaces x
                            call zs%set_value(cmplx(r(2),0,8))
                            call stack%set(zs,1)
                            call zs%set_value(cmplx(r(1),0,8))
                            call stack%push(zs)
                        else
                            call zs%set_value(cmplx(r(1),0,8))
                            call stack%set(zs,1)
                        end if
                    else
                        write(*,'(a)') '***Error: argument out of range, must be > -1/e'
                    end if
                end if
            end block

        case('!')
            if (.not. require_operands(1, command)) return
            zs = stack%peek(1)
            if (zs%is_positive_real()) then
                call invoke_unary(fact_fr, command)
            else
                goto 901
            end if

        case('ncr')
            if (.not. require_operands(2, command)) return
            zs = stack%peek(1)
            us = stack%peek(2)
            if (zs%is_positive_real() .and. us%is_positive_real()) then
                call invoke_binary(ncr_fr, command)
            else
                goto 901
            end if

        case('npr')
            if (.not. require_operands(2, command)) return
            zs = stack%peek(1)
            us = stack%peek(2)
            if (zs%is_positive_real() .and. us%is_positive_real()) then
                call invoke_binary(npr_fr, command)
            else
                goto 901
            end if

        case('m0+','m1+','m2+','m3+','m4+','m5+','m6+','m7+','m8+','m9+', &
             'mi+','m(i)+')
           if (.not. require_operands(1, command)) return
           if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
           if (.not. memory_is_number(m, command)) return
           mem(m) = mem(m) + stack%peek(1)

        case('m0-','m1-','m2-','m3-','m4-','m5-','m6-','m7-','m8-','m9-', &
             'mi-','m(i)-')
           if (.not. require_operands(1, command)) return
           if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
           if (.not. memory_is_number(m, command)) return
           mem(m) = mem(m) - stack%peek(1)

        case('m0*','m1*','m2*','m3*','m4*','m5*','m6*','m7*','m8*','m9*', &
             'mi*','m(i)*')
           if (.not. require_operands(1, command)) return
           if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
           if (.not. memory_is_number(m, command)) return
           mem(m) = mem(m) * stack%peek(1)

        case('m0/','m1/','m2/','m3/','m4/','m5/','m6/','m7/','m8/','m9/', &
             'mi/','m(i)/')
           if (.not. require_operands(1, command)) return
           if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
           if (.not. memory_is_number(m, command)) return
           mem(m) = mem(m) / stack%peek(1)

        case('st0','st1','st2','st3','st4','st5','st6','st7','st8','st9', &
             'sti','st(i)')
           if (.not. require_operands(1, command, matrix_ok=.true.)) return
           if (.not. memory_named(trim(command(3:)), command, m)) return
           mem(m) = stack%peek(1)

        case('sw0','sw1','sw2','sw3','sw4','sw5','sw6','sw7','sw8','sw9', &
             'swi','sw(i)')
           if (.not. require_operands(1, command, matrix_ok=.true.)) return
           if (.not. memory_named(trim(command(3:)), command, m)) return
           zs = stack%peek(1)
           call stack%set(mem(m))
           mem(m) = zs

        case('rc0','rc1','rc2','rc3','rc4','rc5','rc6','rc7','rc8','rc9', &
             'rci','rc(i)')
           if (.not. memory_named(trim(command(3:)), command, m)) return
           call stack%push(mem(m))

        case('cl0','cl1','cl2','cl3','cl4','cl5','cl6','cl7','cl8','cl9', &
             'cli','cl(i)')
           if (.not. memory_named(trim(command(3:)), command, m)) return
           mem(m) = rpn_t()

        case('msh')
            block
                integer :: i
                write(6,'(i3,a,dt)') (i,': ',mem(i),i=0,MEM_I-1)
                write(6,'(a,dt)') '  i: ',mem(MEM_I)
            end block

        case('fix0','fix1','fix2','fix3','fix4','fix5','fix6','fix7','fix8','fix9')
           read(command(4:4),'(i1)') m
           call set_places(m)

        case('DEG','deg','DEGREES','degrees')
            call toggle_degrees_mode(.true.)

        case('RAD','rad','RADIANS','radians')
            call toggle_degrees_mode(.false.)

        case('mC','COMPLEX','complex')
           complex_mode = .true.

        case('mR','REAL','real')
           complex_mode = .false.

        case('point')
           call set_decimal_comma(.false.)

        case('comma')
           call set_decimal_comma(.true.)

        case('mV','VERBOSE','verbose')
           veMode = .true.

        case('mT','TERSE','terse')
           veMode = .false.

        case('?')
           write(6,advance='no',fmt='(a)') 'Status: '
           write(6,advance='no',fmt='(2a)') merge('degrees','radians',degrees_mode),' ; '
           write(6,advance='no',fmt='(a,i0)') 'dp = ',get_places()
           if (complex_mode) then
              write(6,advance='no',fmt='(a)') ' ; mode = complex'
           else
              write(6,advance='no',fmt='(a)') ' ; mode = real'
           end if
           write(6,advance='no',fmt='(2a)') ' ; decimal = ',merge('comma','point',decimal_mark() == ',')
           write(6,advance='no',fmt='(2a)') ' ; units = ',unit_to%names()
           write(6,advance='no',fmt='(a,i0)') ' ; stack size = ',stack%get_size()
           write(6,'(a/)') ''

        case('to','→')
           pending_to = .true.

        case('x=0','x!=0','x≠0','x<0','x>0','x<=0','x≤0','x>=0','x≥0', &
             'x=y','x!=y','x≠y','x<y','x>y','x<=y','x≤y','x>=y','x≥y')
           call apply_test(command)

        case('sf0','sf1','sf2','sf3','sf4','sf5','sf6','sf7','sf8','sf9')
           read(command(3:3),'(i1)',err=901) m
           flags(m) = .true.

        case('cf0','cf1','cf2','cf3','cf4','cf5','cf6','cf7','cf8','cf9')
           read(command(3:3),'(i1)',err=901) m
           flags(m) = .false.

        case('fs?0','fs?1','fs?2','fs?3','fs?4','fs?5','fs?6','fs?7','fs?8','fs?9')
           read(command(4:4),'(i1)',err=901) m
           skip_next = .not. flags(m)

        case('fc?0','fc?1','fc?2','fc?3','fc?4','fc?5','fc?6','fc?7','fc?8','fc?9')
           read(command(4:4),'(i1)',err=901) m
           skip_next = flags(m)

        case('isg0','isg1','isg2','isg3','isg4','isg5','isg6','isg7','isg8','isg9', &
             'dse0','dse1','dse2','dse3','dse4','dse5','dse6','dse7','dse8','dse9', &
             'isgi','isg(i)','dsei','dse(i)')
           if (.not. memory_named(trim(command(4:)), command, m)) return
           call apply_counter(command, m)

        case('pse')
           call stack%print(veMode)
           flush(6)
           if (running) halt_request = input_waiting(PSE_MS)

        case('help','h')
           call help

        case default
            ! Units: '→mm' sets a target; a bare unit name converts x; a
            ! quantity literal pushes its metric value. Anything else keeps
            ! the reading below.
            if (index(command, '→') == 1) then
                call set_to(command(len('→')+1:))
                return
            end if
            if (is_unit(command)) then
                call apply_unit(command)
                return
            end if
            quantity: block
                type(quantity_t) :: q
                character(len=:), allocatable :: s
                q = parse_quantity(command, decimal_mark(), unit_to)
                if (q%status == Q_NOT_QUANTITY) exit quantity
                if (q%ok()) then
                    call stack%push(cmplx(q%value,0.0d0,8))
                    if (interactive) then
                        call to_string(q%value, s)
                        write(6,'(a)') command//' = '//s//' '//q%label()
                    end if
                else
                    call report_error(command//' ??? '//q%reason())
                end if
                return
            end block quantity

            ! Process constants first
            block
                integer :: lc,split_idx,end_idx
                logical :: is_integer
                character(len=:), allocatable :: re_comp, im_comp
                lc = len_trim(command)
                is_integer = (index(command,'.') == 0)
                if (complex_mode) then
                    if (command(1:1) == '(') then
                        ! (re,im) -- (re;im) in comma mode
                        split_idx = index(command,value_separator())
                        end_idx = index(command,')')
                        if (split_idx == 0 .or. end_idx < split_idx) goto 901
                        re_comp = command(2:split_idx-1)
                        im_comp = command(split_idx+1:end_idx-1)
                        if (constants%contains(re_comp)) then
                            z%re = constants%get_value(re_comp)
                        else
                            if (.not. read_number(re_comp, z%re)) goto 901
                        end if
                        if (constants%contains(im_comp)) then
                            z%im = constants%get_value(im_comp)
                        else
                            if (.not. read_number(im_comp, z%im)) goto 901
                        end if
                        if (command(lc:lc) == 'p') then
                            call stack%push(z,.false.)
                        else
                            call stack%push(z)
                        end if
                    else
                        if (constants%contains(command)) then
                            x = constants%get_value(command)
                        else
                            if (.not. read_number(command, x)) goto 901
                        end if
                        call stack%push(cmplx(x,0.0d0,8))
                    end if

                else
                    if (constants%contains(command)) then
                        x = constants%get_value(command)
                    else if (stats%contains(command)) then
                        x = stats%get_value(command)
                    else
                        if (.not. read_number(command, x)) goto 901
                    end if
                    call stack%push(cmplx(x,0.0d0,8))
                end if
            end block
        end select
        return

901 continue
        ! Not the calculator's: a label of the program, or unknown
        if (prog%find(command) > 0) then
            call_label = command
        else
            call report_error(command//' ???')
        end if
        return

    end subroutine apply_calc

    subroutine calculate_stats
        real(8) :: a, b, c, sxy
        real(8) :: s(5,2)

        if (n_seq == 0) then
            write(6,'(a)') 'empty set { } -- no statistics'
            return
        end if

        call summary_stats(x_seq(1:n_seq),s(1,1),s(2,1),s(3,1),s(4,1),s(5,1))
        call stats%set('n',real(n_seq,8))
        call stats%set('ux',s(1,1))
        call stats%set('mx',s(2,1))
        call stats%set('sx',s(3,1))
        call stats%set('lqx',s(4,1))
        call stats%set('uqx',s(5,1))
        if (seq_is_x) then
                 write(6,10) '    count n -> ',n_seq
            call print_value('    mean ux -> ',s(1,1))
            call print_value('  stddev sx -> ',s(3,1))
            call print_value('  median mx -> ',s(2,1))
            call print_value('lower_q lqx -> ',s(4,1))
            call print_value('upper_q uqx -> ',s(5,1))
       else
            call summary_stats(y_seq(1:n_seq),s(1,2),s(2,2),s(3,2),s(4,2),s(5,2))
                 write(6,10) '    count n        -> ',n_seq
            call print_value('    means ux , uy  -> ',s(1,1),s(1,2))
            call print_value('  stddevs sx , sy  -> ',s(3,1),s(3,2))
            call print_value('  medians mx , my  -> ',s(2,1),s(2,2))
            call print_value('lower_qs lqx , lqy -> ',s(4,1),s(4,2))
            call print_value('upper_qs uqx , uqy -> ',s(5,1),s(5,2))
            call stats%set('uy',s(1,2))
            call stats%set('my',s(2,2))
            call stats%set('sy',s(3,2))
            call stats%set('lqy',s(4,2))
            call stats%set('uqy',s(5,2))

            regression: block
                real(8) :: sxx, syy
                if (n_seq < 2) then
                    write(6,'(/a)') 'Regression: needs at least 2 points'
                    exit regression
                end if
                associate (x => x_seq(1:n_seq), y => y_seq(1:n_seq))
                    sxx = r_cov(x, x)
                    syy = r_cov(y, y)
                    sxy = r_cov(x, y)
                end associate
                ! A vertical line has no gradient
                if (sxx == 0) then
                    write(6,'(/a)') 'Regression: x is constant -- no fit'
                    exit regression
                end if
                a = sxy/sxx
                b = s(1,2) - a*s(1,1)
                call stats%set('a',a)
                call stats%set('b',b)
                call stats%set('cov',sxy)
                write(6,'(/a)') 'Regression:  y = ax + b'
                call print_value('   gradient a      ->',a)
                call print_value('  intercept b      -> ',b)
                call print_value(' covariance cov    -> ',sxy)
                ! A constant y fits (a = 0) but correlates with nothing
                if (syy == 0) then
                    write(6,'(a)') 'correlation corr   -> undefined, y is constant'
                else
                    c = sxy/sqrt(sxx*syy)
                    call stats%set('corr',c)
                    call print_value('correlation corr   -> ',c)
                end if
            end block regression
        end if
        10 format(a,i0)

    end subroutine calculate_stats

    subroutine print_value(name, x, y)
        character(len=*), intent(in)  :: name
        real(8), intent(in)           :: x
        real(8), intent(in), optional :: y
        character(len=:), allocatable :: fmt_x, fmt_y
        call to_string(x, fmt_x)
        if (present(y)) then
            call to_string(y, fmt_y)
            fmt_x = fmt_x//' '//value_separator()//' '//fmt_y
        end if
        write(6,'(a)') name//fmt_x
    end subroutine print_value

    subroutine summary_stats(a, mean, median, stddev, lower_q, upper_q)
        real(8), intent(in)  :: a(:)
        real(8), intent(out) :: mean, median, stddev, lower_q, upper_q
        real(8) :: b(size(a))
        integer :: m, n
        n = size(a)
        b = a
        mean = sum(b)/n
        stddev = sqrt(r_cov(b, b))
        call sort(b)
        median = calc_median(b, m)
        if (n < 3) then
            lower_q = median
            upper_q = median
        else
            lower_q = calc_median(b(1:m))
            if (mod(n,2) == 0) then
                upper_q = calc_median(b(m+1:n))
            else
                upper_q = calc_median(b(m:n))
            end if
        end if
    end subroutine summary_stats

    function calc_median(a, mid) result(r)
        real(8), intent(in)  :: a(:)
        integer, intent(out), optional :: mid
        real(8) :: r
        integer :: m, n
        n = size(a)
        m = n/2
        if (mod(n,2) == 0) then
            r = (a(m) + a(m+1))/2.0d0
        else
            m = m + 1
            r = a(m)
        end if
        if (present(mid)) then
            mid = m
        end if
    end function calc_median

    ! 'a' won't be very big so a simple n**2 algorithm will do
    subroutine sort(a)
        real(8), intent(inout) :: a(:)
        real(8) :: b(size(a))
        integer :: i, j
        logical :: mask(size(a))
        mask = .true.
        b = a
        do i=1,size(a)
            ! dim=1 gives the scalar location of the minimum unmasked element
            j = minloc(b, dim=1, mask=mask)
            a(i) = b(j)
            mask(j) = .false.
        end do
    end subroutine

    subroutine toggle_degrees_mode(new_mode)
        logical, intent(in) :: new_mode
        integer    :: i
        type(rpn_t) :: rz

        ! Only do something if the modes are different
        if (new_mode .eqv. degrees_mode) return

        degrees_mode = .not. degrees_mode

        ! Convert all polar complex numbers
        ! 1) In the stack
        do i=1,stack%get_size()
            rz = stack%peek(i)
            call update_angle_unit(rz)
            call stack%set(rz,i)
        end do

        ! 2) in memory
        do i=lbound(mem,1),ubound(mem,1)
            call update_angle_unit(mem(i))
        end do

        ! 3) in multiple roots
        do i=1,nroots
            call update_angle_unit(roots(i))
        end do

    end subroutine toggle_degrees_mode

    subroutine update_angle_unit(rz)
        type(rpn_t), intent(inout) :: rz
        complex(8) :: zs
        logical    :: is_cart
        zs = rz%get_value(is_cart)
        if (is_cart) return
        zs%im = zs%im*merge(to_deg, to_rad, degrees_mode)
        call rz%set_value(zs,is_cart)
    end subroutine update_angle_unit

    ! Read one number in the current decimal mode. The text is checked against
    ! the number grammar first: a list-directed read on its own accepts 1/2
    ! (as 1), 2*3 (as 3), 1+2 (as 100) and null values without complaint.
    ! x is left alone unless the read succeeds.
    function read_number(text, x) result(ok)
        character(*), intent(in) :: text
        real(8), intent(inout)   :: x
        logical :: ok
        real(8) :: v
        integer :: ios
        ok = is_real_literal(text, decimal_mark())
        if (.not. ok) return
        read(text, *, decimal=decimal_mode(), iostat=ios) v
        ok = ios == 0
        if (ok) x = v
    end function read_number

    ! A test: x against 0 or against y. Nothing on the stack changes; when
    ! the test is false the next step of a running program is skipped. Real
    ! mode compares the real parts, as it shows them. Complex mode compares
    ! whole values for = and !=, and the real parts for the ordered tests.
    subroutine apply_test(command)
        character(*), intent(in) :: command
        complex(8) :: a, b
        logical    :: t, same
        integer    :: n

        n = len(command)
        b = (0.0d0, 0.0d0)
        if (command(n:n) == 'y') then
            if (.not. require_operands(2, command)) return
            b = cartesian_value(stack%peek(2))
        else
            if (.not. require_operands(1, command)) return
        end if
        a = cartesian_value(stack%peek(1))
        if (complex_mode) then
            same = a == b
        else
            same = a%re == b%re
        end if
        select case (command(2:n-1))
        case ('=');        t = same
        case ('!=','≠');   t = .not. same
        case ('<');        t = a%re <  b%re
        case ('>');        t = a%re >  b%re
        case ('<=','≤');   t = a%re <= b%re
        case default;      t = a%re >= b%re
        end select
        skip_next = .not. t
    end subroutine apply_test

    ! isg and dse: memory m holds a loop counter nnnnn.xxxii, where nnnnn is
    ! the count, xxx the limit and ii the step (00 counts as 1). isg adds the
    ! step and the next step of the program is skipped once the count is
    ! over the limit; dse takes it away and skips once the count is at or
    ! under the limit. The fraction is read to the nearest fifth place. Only
    ! the real part of the memory is the counter.
    subroutine apply_counter(command, m)
        character(*), intent(in) :: command
        integer, intent(in)      :: m
        real(8), parameter :: places = 1.0d5, biggest = 1.0d10
        complex(8) :: w
        real(8)    :: a
        integer(8) :: count, frac, limit, by

        w = cartesian_value(mem(m))
        a = abs(w%re)
        if (mem(m)%is_matrix()) a = biggest
        if (.not. a < biggest) then
            call report_error(command//' ??? not a counter')
            return
        end if
        count = int(a, 8)
        frac  = nint((a - count)*places, 8)
        if (frac == nint(places, 8)) then
            count = count + 1
            frac  = 0
        end if
        if (w%re < 0) count = -count
        limit = frac/100
        by    = merge(1_8, mod(frac, 100_8), mod(frac, 100_8) == 0)
        if (command(1:3) == 'isg') then
            count = count + by
            skip_next = count > limit
        else
            count = count - by
            skip_next = count <= limit
        end if
        a = sign(abs(real(count, 8)) + frac/places, real(count, 8))
        call mem(m)%set_value(cmplx(a, w%im, 8), is_cartesian=.true.)
    end subroutine apply_counter

    ! The memory a command names: a digit, 'i' for the index memory, or
    ! '(i)' for the memory whose number is in the index memory
    function memory_named(spec, command, m) result(ok)
        character(*), intent(in) :: spec, command
        integer, intent(out)     :: m
        logical :: ok
        integer(8) :: n

        m = 0
        ok = .true.
        select case (spec)
        case ('i')
            m = MEM_I
        case ('(i)')
            ok = index_number(n)
            if (ok) ok = n >= 0 .and. n < MEM_I
            if (ok) then
                m = int(n)
            else
                call report_error(command//' ??? no memory '//index_name())
            end if
        case default
            m = iachar(spec(1:1)) - iachar('0')
        end select
    end function memory_named

    ! The whole number in the index memory: the integer part of its real
    ! part. False when that is not a number that can be counted with.
    function index_number(n) result(ok)
        integer(8), intent(out) :: n
        logical :: ok
        real(8), parameter :: biggest = 1.0d15
        complex(8) :: w

        w = cartesian_value(mem(MEM_I))
        ok = abs(w%re) < biggest .and. .not. mem(MEM_I)%is_matrix()
        n = 0
        if (ok) n = int(w%re, 8)
    end function index_number

    ! The index memory's number as the name of a label or a memory
    function index_name() result(name)
        character(len=:), allocatable :: name
        character(len=24) :: buf
        integer(8) :: n

        if (index_number(n)) then
            write(buf,'(i0)') n
            name = trim(buf)
        else
            name = '?'
        end if
    end function index_name

    ! The label a 'gto' or 'gsb' names: as written, or for '(i)' the number
    ! in the index memory
    function label_named(name) result(label)
        character(*), intent(in) :: name
        character(len=:), allocatable :: label
        if (name == INDIRECT) then
            label = index_name()
        else
            label = name
        end if
    end function label_named

    ! What to say when that label is not there
    function no_such_label(kind, name) result(text)
        integer, intent(in)      :: kind
        character(*), intent(in) :: name
        character(len=:), allocatable :: text
        text = control_word(kind)//' '//name//' ??? no such label'
        if (name == INDIRECT) text = text//' '//index_name()
    end function no_such_label

    function cartesian_value(z) result(w)
        type(rpn_t), intent(in) :: z
        complex(8)  :: w
        type(rpn_t) :: c
        if (z%is_cartesian()) then
            w = z%get_value()
        else
            c = to_cartesian(z)
            w = c%get_value()
        end if
    end function cartesian_value

    ! Stack-underflow guard: report like an unknown command and leave the
    ! stack untouched so the following stack dump shows the unchanged state
    !
    ! The operands must be numbers too, unless the command says that it
    ! takes a matrix (matrix_ok): so whatever checks its operands here
    ! refuses a matrix without knowing of them.
    function require_operands(n, command, matrix_ok) result(r)
        integer, intent(in)      :: n
        character(*), intent(in) :: command
        logical, intent(in), optional :: matrix_ok
        logical :: r
        character(len=12) :: num
        type(rpn_t) :: z
        integer :: i
        r = stack%get_size() >= n
        if (.not. r) then
            if (n == 1) then
                call report_error(command//' ??? needs 1 operand')
            else
                write(num,'(i0)') n
                call report_error(command//' ??? needs '//trim(num)//' operands')
            end if
            return
        end if
        if (present(matrix_ok)) return
        do i = 1, n
            z = stack%peek(i)
            if (z%is_matrix()) r = .false.
        end do
        if (.not. r) call report_error(command//' ??? not for a matrix')
    end function require_operands

    ! x must be a matrix
    function require_matrix(command) result(r)
        character(*), intent(in) :: command
        logical :: r
        type(rpn_t) :: z
        r = require_operands(1, command, matrix_ok=.true.)
        if (.not. r) return
        z = stack%peek(1)
        r = z%is_matrix()
        if (.not. r) call report_error(command//' ??? needs a matrix')
    end function require_matrix

    ! A memory that a command is to do arithmetic in must hold a number
    function memory_is_number(m, command) result(r)
        integer, intent(in)      :: m
        character(*), intent(in) :: command
        logical :: r
        r = .not. mem(m)%is_matrix()
        if (.not. r) call report_error(command//' ??? not for a matrix')
    end function memory_is_number

    ! The number of rows or columns that a value asks for: a whole number
    ! from 1 to MAT_MAX_DIM
    function matrix_size(z, command, n) result(r)
        type(rpn_t), intent(in)  :: z
        character(*), intent(in) :: command
        integer, intent(out)     :: n
        logical :: r
        character(len=12) :: num
        complex(8) :: w
        n = 0
        w = cartesian_value(z)
        r = w%im == 0 .and. w%re >= 1 .and. w%re <= MAT_MAX_DIM
        if (r) r = w%re == aint(w%re)
        if (r) then
            n = int(w%re)
        else
            write(num,'(i0)') MAT_MAX_DIM
            call report_error(command//' ??? needs a whole size from 1 to '//trim(num))
        end if
    end function matrix_size

    ! The row or column that a value names: a whole number from 1 to limit
    function element_index(z, limit, command, n) result(r)
        type(rpn_t), intent(in)  :: z
        integer, intent(in)      :: limit
        character(*), intent(in) :: command
        integer, intent(out)     :: n
        logical :: r
        complex(8) :: w
        n = 0
        r = .not. z%is_matrix()
        if (r) then
            w = cartesian_value(z)
            r = w%im == 0 .and. w%re >= 1 .and. w%re <= limit
            if (r) r = w%re == aint(w%re)
        end if
        if (r) then
            n = int(w%re)
        else
            call report_error(command//' ??? no such element')
        end if
    end function element_index

    ! Arithmetic with a matrix among its two operands: `done` is false when
    ! there is none (or too few operands), and the command goes on as it
    ! does for numbers. y is the matrix typed first, so `A B *` is A B.
    ! `op` is the operation whatever the command was spelt as ('r' the
    ! root, ^/x).
    function matrix_binary(op, command) result(done)
        character(1), intent(in) :: op
        character(*), intent(in) :: command
        logical :: done
        type(rpn_t) :: xs, ys, rs
        complex(8), allocatable :: a(:,:), b(:,:), c(:,:)
        complex(8) :: s
        character(len=:), allocatable :: reason
        logical :: x_mat, y_mat

        done = .false.
        if (stack%get_size() < 2) return
        xs = stack%peek(1)
        ys = stack%peek(2)
        x_mat = xs%is_matrix()
        y_mat = ys%is_matrix()
        if (.not. (x_mat .or. y_mat)) return
        done = .true.

        a = ys%get_matrix()
        b = xs%get_matrix()
        work: block
            if (x_mat .and. y_mat) then
                select case (op)
                case ('+', '-')
                    if (any(shape(a) /= shape(b))) then
                        reason = 'matrices differ in shape'
                    else if (op == '+') then
                        c = a + b
                    else
                        c = a - b
                    end if
                case ('*')
                    if (size(a, 2) /= size(b, 1)) then
                        reason = 'columns of y differ from rows of x'
                    else
                        c = matmul(a, b)
                    end if
                case ('/')
                    ! B A / is the X with A X = B, or the nearest to it
                    if (size(a, 1) /= size(b, 1)) then
                        reason = 'rows of y differ from rows of x'
                    else
                        call solve_or_fit(b, a, c, reason)
                    end if
                case default
                    reason = 'not for a matrix'
                end select
                exit work
            end if

            ! a number and a matrix
            if (y_mat) then
                s = cartesian_value(xs)
            else
                s = cartesian_value(ys)
            end if
            select case (op)
            case ('*')
                if (y_mat) then
                    c = a*s
                else
                    c = s*b
                end if
            case ('/')
                if (x_mat) then
                    ! a number over a matrix: the number times the inverse
                    call inverse_or_pinv(b, c, reason)
                    if (.not. allocated(reason)) c = s*c
                else if (s == (0.0d0, 0.0d0)) then
                    reason = 'division by zero'
                else
                    c = a/s
                end if
            case ('^')
                if (x_mat) then
                    call number_to_matrix(s, b, c, reason)
                else if (size(a, 1) /= size(a, 2)) then
                    reason = 'needs a square matrix'
                else if (.not. is_whole_power(s)) then
                    call matrix_to_power(a, s, c, reason)
                else if (s%re >= 0) then
                    c = matrix_power(a, int(s%re))
                else
                    ! a negative power is that power of the inverse
                    call inverse_or_pinv(a, c, reason)
                    if (.not. allocated(reason)) c = matrix_power(c, int(-s%re))
                end if
            case ('r')
                ! the root of a matrix is its power 1/x
                if (x_mat) then
                    reason = 'not for a matrix'
                else if (size(a, 1) /= size(a, 2)) then
                    reason = 'needs a square matrix'
                else if (s == (0.0d0, 0.0d0)) then
                    reason = 'division by zero'
                else
                    call matrix_to_power(a, 1/s, c, reason)
                end if
            case default
                reason = 'needs two matrices'
            end select
        end block work

        if (allocated(reason)) then
            call report_error(command//' ??? '//reason)
            return
        end if
        xs = stack%pop()
        call rs%set_matrix(c)
        call stack%set(rs)
    end function matrix_binary

    ! The power a matrix can be raised to: a whole number
    pure function is_whole_power(s) result(r)
        complex(8), intent(in) :: s
        logical :: r
        r = s%im == 0 .and. abs(s%re) <= huge(1)
        if (r) r = s%re == aint(s%re)
    end function is_whole_power

    ! The commands that go by the singular values of the matrix in x, which
    ! they take: sv leaves the values as a column, largest first; svd leaves
    ! U, S and V (z, y, x) with A = U S V^H and S diagonal; rank, nullity
    ! and cond leave a number; pinv leaves the pseudo-inverse. null leaves
    ! the vectors that the matrix takes to zero, as columns: those of V past
    ! the rank. A matrix with fewer rows than columns is given rows of zeros
    ! to make it square first, so that V has every column.
    subroutine singular_values(command)
        character(*), intent(in) :: command
        type(rpn_t) :: zs
        complex(8), allocatable :: a(:,:), u(:,:), v(:,:), d(:,:)
        real(8), allocatable    :: s(:)
        integer :: st, i, rank, m, n

        if (.not. require_matrix(command)) return
        zs = stack%peek(1)
        a = zs%get_matrix()
        m = size(a, 1)
        n = size(a, 2)
        select case(command)
        case('svd')
            call linalg_svd(a, s, u, v, stat=st)
        case('null')
            allocate(d(max(m, n), n))
            d = 0
            d(:m,:) = a
            call linalg_svd(d, s, v=v, stat=st)
        case('pinv')
            call linalg_pinv(a, d, stat=st)
        case default
            call linalg_svd(a, s, stat=st)
        end select
        if (st == linalg_err_value) then
            call report_error(command//' ??? needs finite elements')
            return
        else if (st /= linalg_ok) then
            call report_error(command//' ??? did not converge')
            return
        end if
        rank = 0
        select case(command)
        case('rank', 'nullity', 'null')
            rank = linalg_svd_rank(s, m, n)
            if (command == 'null' .and. rank == n) then
                call report_error(command//' ??? no null space')
                return
            end if
        end select

        zs = stack%pop()
        select case(command)
        case('sv')
            call zs%set_matrix(reshape(cmplx(s, 0, 8), [size(s), 1]))
            call stack%push(zs)
        case('svd')
            allocate(d(size(s), size(s)))
            d = 0
            do i = 1, size(s)
                d(i,i) = s(i)
            end do
            call zs%set_matrix(u)
            call stack%push(zs)
            call zs%set_matrix(d)
            call stack%push(zs)
            call zs%set_matrix(v)
            call stack%push(zs)
        case('rank')
            call stack%push(cmplx(rank, 0, 8))
        case('nullity')
            call stack%push(cmplx(n - rank, 0, 8))
        case('null')
            call zs%set_matrix(settled_columns(v(:, rank+1:)))
            call stack%push(zs)
        case('cond')
            call stack%push(cmplx(linalg_svd_cond(s), 0, 8))
        case('pinv')
            call zs%set_matrix(d)
            call stack%push(zs)
        end select
    end subroutine singular_values

    ! Columns of length 1 are settled only up to a factor of size 1: each
    ! is turned so that its largest element, the first of them if several
    ! are as large, is real and positive, and the same matrix always gives
    ! the same columns.
    pure function settled_columns(v) result(r)
        complex(8), intent(in) :: v(:,:)
        complex(8) :: r(size(v, 1), size(v, 2))
        real(8), parameter :: NEAR = 1 - 1.0d-8
        integer :: j, k

        r = v
        do j = 1, size(v, 2)
            k = findloc(abs(v(:,j)) >= NEAR*maxval(abs(v(:,j))), .true., dim=1)
            if (k == 0) cycle
            if (v(k,j) == (0.0d0, 0.0d0)) cycle
            r(:,j) = v(:,j)*conjg(v(k,j))/abs(v(k,j))
            r(k,j) = cmplx(abs(v(k,j)), 0, 8)
        end do
    end function settled_columns

    ! The commands that go by the eigenvalues of the square matrix in x,
    ! which they take: ev leaves the values as a column; eig leaves V and D
    ! (y, x) with A V = V D, the columns of V the eigenvectors and D
    ! diagonal. The order is descending real part, then descending
    ! imaginary part. Outside complex mode a number shows only its real
    ! part, so a matrix whose eigenvalues are complex is refused there.
    subroutine eigen_values(command)
        character(*), intent(in) :: command
        type(rpn_t) :: zs
        complex(8), allocatable :: a(:,:), w(:), v(:,:), d(:,:)
        real(8), allocatable    :: ar(:,:)
        integer :: st, i

        if (.not. require_matrix(command)) return
        zs = stack%peek(1)
        a = zs%get_matrix()
        if (size(a, 1) /= size(a, 2)) then
            call report_error(command//' ??? needs a square matrix')
            return
        end if
        ! A matrix of real numbers by the real face, which returns complex
        ! eigenvalues as exact conjugate pairs and real ones as real
        if (all(a%im == 0)) then
            ar = a%re
            if (command == 'eig') then
                call linalg_eig(ar, w, v, stat=st)
            else
                call linalg_eig(ar, w, stat=st)
            end if
        else if (command == 'eig') then
            call linalg_eig(a, w, v, stat=st)
        else
            call linalg_eig(a, w, stat=st)
        end if
        if (st == linalg_err_value) then
            call report_error(command//' ??? needs finite elements')
            return
        else if (st /= linalg_ok) then
            call report_error(command//' ??? did not converge')
            return
        end if
        if (.not. complex_mode) then
            if (any(w%im /= 0)) then
                call report_error(command//' ??? needs complex mode')
                return
            end if
        end if

        zs = stack%pop()
        if (command == 'eig') then
            allocate(d(size(w), size(w)))
            d = 0
            do i = 1, size(w)
                d(i,i) = w(i)
            end do
            call zs%set_matrix(v)
            call stack%push(zs)
            call zs%set_matrix(d)
            call stack%push(zs)
        else
            call zs%set_matrix(reshape(w, [size(w), 1]))
            call stack%push(zs)
        end if
    end subroutine eigen_values

    ! A function of a number, of the square matrix in x: `done` is false
    ! when x is not a matrix or the function is not one that a matrix has.
    ! The whole powers are products and the exponentials are the series
    ! (linalg_expm), so every square matrix has them. The roots, the
    ! logarithms and the trigonometric and hyperbolic functions are
    ! V f(D) V^-1, `action` applied to each eigenvalue, which a defective
    ! matrix has not the eigenvectors for. `action` is the function of a
    ! number, so the angle mode is honoured as it is for a number.
    function matrix_function(action, command) result(done)
        procedure(unary_f), pointer, intent(in) :: action
        character(*), intent(in) :: command
        logical :: done
        type(rpn_t) :: xs, fs
        complex(8), allocatable :: a(:,:), c(:,:), w(:), v(:,:), vi(:,:), f(:)
        character(len=:), allocatable :: reason
        real(8) :: scale
        integer :: power, i
        logical :: is_log

        done = .false.
        if (stack%get_size() < 1) return
        xs = stack%peek(1)
        if (.not. xs%is_matrix()) return
        power  = 0
        scale  = 0
        is_log = .false.
        select case (command)
        case ('^2', 'sq')
            power = 2
        case ('^3', 'cb')
            power = 3
        case ('exp', 'alog')
            scale = 1
        case ('^*2', 'alog2')
            scale = log(2.0d0)
        case ('^*10', 'alog10')
            scale = log(10.0d0)
        case ('ln', 'log', 'log2', 'log10')
            is_log = .true.
        case ('^/2', 'sqrt', '√', '^/3', 'cbrt')
        case ('sin', 'cos', 'tan', 'sec', 'csc', 'cosec', 'cot')
        case ('asin', 'acos', 'atan', 'asec', 'acsc', 'acosec', 'acot')
        case ('sinh', 'cosh', 'tanh', 'sech', 'csch', 'cosech', 'coth')
        case ('asinh', 'acosh', 'atanh', 'asech', 'acsch', 'acosech', 'acoth')
        case default
            return
        end select
        done = .true.

        a = xs%get_matrix()
        work: block
            if (size(a, 1) /= size(a, 2)) then
                reason = 'needs a square matrix'
                exit work
            end if
            if (power > 0) then
                c = matrix_power(a, power)
                exit work
            end if
            if (scale > 0) then
                call matrix_exp(cmplx(scale, 0, 8)*a, c, reason)
                exit work
            end if
            call matrix_spectrum(a, w, v, vi, reason)
            if (allocated(reason)) exit work
            if (is_log) then
                if (any(negligible(w))) then
                    reason = 'singular matrix'
                    exit work
                end if
            end if
            allocate(f(size(w)))
            do i = 1, size(w)
                call fs%set_value(w(i))
                fs   = action(fs)
                f(i) = fs%get_value()
            end do
            ! A pole (tan 90, cot 0) gives an infinity or a NaN
            if (.not. all(abs(f%re) <= huge(1.0d0) .and. abs(f%im) <= huge(1.0d0))) then
                reason = 'not finite at an eigenvalue'
                exit work
            end if
            call matrix_from_spectrum(all(a%im == 0), w, f, v, vi, c, reason)
        end block work

        if (allocated(reason)) then
            call report_error(command//' ??? '//reason)
            return
        end if
        call xs%set_matrix(c)
        call stack%set(xs)
    end function matrix_function

    ! A square matrix to a power that is not a whole number, as
    ! V D^s V^-1.
    subroutine matrix_to_power(a, s, c, reason)
        complex(8), intent(in) :: a(:,:), s
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        complex(8), allocatable :: w(:), v(:,:), vi(:,:), f(:)
        logical, allocatable :: zero(:)
        integer :: i

        call matrix_spectrum(a, w, v, vi, reason)
        if (allocated(reason)) return
        zero = negligible(w)
        if (any(zero)) then
            if (s%re <= 0) then
                reason = 'singular matrix'
                return
            end if
        end if
        allocate(f(size(w)))
        do i = 1, size(w)
            if (zero(i)) then
                f(i) = 0
            else if (w(i)%im == 0 .and. w(i)%re > 0 .and. s%im == 0) then
                f(i) = cmplx(w(i)%re**s%re, 0, 8)
            else
                f(i) = w(i)**s
            end if
        end do
        call matrix_from_spectrum(all(a%im == 0), w, f, v, vi, c, reason)
    end subroutine matrix_to_power

    ! A number to the power of a square matrix: s^A = exp(A ln s)
    subroutine number_to_matrix(s, a, c, reason)
        complex(8), intent(in) :: s, a(:,:)
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason

        if (size(a, 1) /= size(a, 2)) then
            reason = 'needs a square matrix'
        else if (s == (0.0d0, 0.0d0)) then
            reason = 'needs a number that is not zero'
        else if (s%im == 0 .and. s%re > 0) then
            call matrix_exp(cmplx(log(s%re), 0, 8)*a, c, reason)
        else if (all(a%im == 0) .and. .not. complex_mode) then
            reason = 'needs complex mode'
        else
            call matrix_exp(log(s)*a, c, reason)
        end if
    end subroutine number_to_matrix

    ! The exponential of a square matrix; a matrix of real numbers by the
    ! real face, so that its exponential is real exactly.
    subroutine matrix_exp(a, c, reason)
        complex(8), intent(in) :: a(:,:)
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        real(8), allocatable :: ar(:,:), cr(:,:)
        integer :: st

        if (all(a%im == 0)) then
            ar = a%re
            call linalg_expm(ar, cr, stat=st)
            if (st == linalg_ok) c = cmplx(cr, 0, 8)
        else
            call linalg_expm(a, c, stat=st)
        end if
        select case (st)
        case (linalg_ok)
        case (linalg_err_value)
            reason = 'needs finite elements'
        case default
            reason = 'overflow'
        end select
    end subroutine matrix_exp

    ! The eigenvalues w and eigenvectors V of a square matrix, with the
    ! inverse of V, for a function of the matrix. A Hermitian matrix has
    ! orthonormal vectors and V^-1 = V^H. Any other may be defective, or
    ! so near it that V f(D) V^-1 would lose the answer: it is refused when
    ! the condition of V is over DEFECT_COND.
    subroutine matrix_spectrum(a, w, v, vi, reason)
        complex(8), intent(in) :: a(:,:)
        complex(8), allocatable, intent(out) :: w(:), v(:,:), vi(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        real(8), parameter   :: DEFECT_COND = 1.0d6
        real(8), allocatable :: ar(:,:), wr(:), vr(:,:), s(:)
        logical :: is_real, hermitian, singular
        integer :: st

        is_real   = all(a%im == 0)
        hermitian = all(a == conjg(transpose(a)))
        if (is_real) ar = a%re
        if (hermitian) then
            if (is_real) then
                call linalg_eigh(ar, wr, vr, stat=st)
                if (st == linalg_ok) v = cmplx(vr, 0, 8)
            else
                call linalg_eigh(a, wr, v, stat=st)
            end if
            if (st == linalg_ok) then
                w  = cmplx(wr, 0, 8)
                vi = conjg(transpose(v))
            end if
        else if (is_real) then
            call linalg_eig(ar, w, v, stat=st)
        else
            call linalg_eig(a, w, v, stat=st)
        end if
        if (st == linalg_err_value) then
            reason = 'needs finite elements'
        else if (st /= linalg_ok) then
            reason = 'did not converge'
        end if
        if (allocated(reason) .or. hermitian) return

        call linalg_svd(v, s, stat=st)
        singular = st /= linalg_ok
        if (.not. singular) singular = .not. linalg_svd_cond(s) <= DEFECT_COND
        if (.not. singular) call matrix_inverse(v, vi, singular)
        if (singular) reason = 'defective matrix'
    end subroutine matrix_spectrum

    ! V f(D) V^-1. A matrix of real numbers has a real function of itself
    ! when f is real at each real eigenvalue, the complex ones being
    ! conjugate pairs: the imaginary parts are then rounding and go.
    ! Otherwise the result is complex, and needs complex mode to be seen.
    ! A part no larger than the rounding of the sum that made it is made
    ! zero. The measure is taken element by element: each term of the sum
    ! may be wrong by rounding in V and V^-1, except where they are zero
    ! exactly, so a small element of a diagonal matrix is kept beside a
    ! large one.
    subroutine matrix_from_spectrum(was_real, w, f, v, vi, c, reason)
        logical, intent(in)    :: was_real
        complex(8), intent(in) :: w(:), f(:), v(:,:), vi(:,:)
        complex(8), allocatable, intent(out) :: c(:,:)
        character(len=:), allocatable, intent(inout) :: reason

        real(8), allocatable :: p(:,:), q(:,:), small(:,:)

        c = matmul(v*spread(f, 1, size(f)), vi)
        p = merge(maxval(abs(v)),  0.0d0, v  /= (0.0d0, 0.0d0))
        q = merge(maxval(abs(vi)), 0.0d0, vi /= (0.0d0, 0.0d0))
        small = 16*epsilon(1.0d0)*matmul(p*spread(abs(f), 1, size(f)), q)
        where (abs(c%re) <= small) c%re = 0
        where (abs(c%im) <= small) c%im = 0
        if (.not. was_real) return
        if (all(f%im == 0 .or. w%im /= 0)) then
            c = cmplx(c%re, 0, 8)
        else if (.not. complex_mode) then
            reason = 'needs complex mode'
        end if
    end subroutine matrix_from_spectrum

    ! The eigenvalues that are zero beside the largest
    pure function negligible(w) result(r)
        complex(8), intent(in) :: w(:)
        logical :: r(size(w))
        r = abs(w) <= size(w)*epsilon(1.0d0)*maxval(abs(w))
    end function negligible

    ! A command of one operand that is a matrix: `done` is false when x is
    ! not one. '-' negates it, '_' conjugates it, 'H' is its Hermitian
    ! conjugate and '/' inverts it.
    function matrix_unary(op, command) result(done)
        character(1), intent(in) :: op
        character(*), intent(in) :: command
        logical :: done
        type(rpn_t) :: xs
        complex(8), allocatable :: c(:,:)
        character(len=:), allocatable :: reason

        done = .false.
        if (stack%get_size() < 1) return
        xs = stack%peek(1)
        if (.not. xs%is_matrix()) return
        done = .true.
        select case (op)
        case ('-')
            call xs%set_matrix(-xs%get_matrix())
        case ('_')
            call xs%set_matrix(conjg(xs%get_matrix()))
        case ('H')
            call xs%set_matrix(conjg(transpose(xs%get_matrix())))
        case ('/')
            call inverse_or_pinv(xs%get_matrix(), c, reason)
            if (allocated(reason)) then
                call report_error(command//' ??? '//reason)
                return
            end if
            call xs%set_matrix(c)
        case default
            call report_error(command//' ??? not for a matrix')
            return
        end select
        call stack%set(xs)
    end function matrix_unary

    ! The X with A X = B. A square matrix that has an inverse by
    ! elimination; one that has none, or is not square, by its
    ! pseudo-inverse: the X for which A X is nearest B, and of those the
    ! smallest. `reason` is set when there is no answer to give.
    subroutine solve_or_fit(a, b, x, reason)
        complex(8), intent(in) :: a(:,:), b(:,:)
        complex(8), allocatable, intent(out) :: x(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        complex(8), allocatable :: p(:,:)
        logical :: singular

        singular = size(a, 1) /= size(a, 2)
        if (.not. singular) call matrix_solve(a, b, x, singular)
        if (.not. singular) return
        call inverse_or_pinv(a, p, reason, pinv_only=.true.)
        if (.not. allocated(reason)) x = matmul(p, b)
    end subroutine solve_or_fit

    ! The inverse of a square matrix that has one, and the pseudo-inverse
    ! of any other.
    subroutine inverse_or_pinv(a, x, reason, pinv_only)
        complex(8), intent(in) :: a(:,:)
        complex(8), allocatable, intent(out) :: x(:,:)
        character(len=:), allocatable, intent(inout) :: reason
        logical, intent(in), optional :: pinv_only
        logical :: singular
        integer :: st

        singular = size(a, 1) /= size(a, 2)
        if (present(pinv_only)) singular = singular .or. pinv_only
        if (.not. singular) call matrix_inverse(a, x, singular)
        if (.not. singular) return
        call linalg_pinv(a, x, stat=st)
        if (st == linalg_err_value) then
            reason = 'needs finite elements'
        else if (st /= linalg_ok) then
            reason = 'did not converge'
        end if
    end subroutine inverse_or_pinv

    pure function identity(n) result(a)
        integer, intent(in) :: n
        complex(8) :: a(n,n)
        integer :: i
        a = 0
        do concurrent (i = 1:n)
            a(i,i) = 1
        end do
    end function identity

    ! '[' opens a matrix: [ [1 2] [3 4] ] row by row, or [ 1 2 3 ] for a
    ! single row
    subroutine matrix_begin()
        in_sequence = 1
        mat_entry   = .true.
        mat_in_row  = .false.
        mat_flat    = .false.
        mat_nrows   = 0
        mat_ncols   = 0
        mat_count   = 0
        mat_n       = 0
        mat_skip    = 0
        if (.not. allocated(mat_buf)) allocate(mat_buf(16))
    end subroutine matrix_begin

    ! One token of a matrix being entered. After a mistake the matrix is
    ! given up, and what is left of it is passed over as far as the bracket
    ! that would have closed it. `taken` is false for a token that ends the
    ! entry and must still be obeyed ('=' and 'q').
    subroutine matrix_token(command, taken)
        character(*), intent(in) :: command
        logical, intent(out)     :: taken
        complex(8)  :: z

        taken = .true.
        select case (command)
        case ('=', 'q', 'quit')
            if (mat_skip == 0) call report_error(command//' ??? matrix not closed')
            call matrix_entry_over()
            taken = .false.
            return
        end select

        if (mat_skip > 0) then
            mat_skip = mat_skip + bracket_step(command)
            if (mat_skip == 0) call matrix_entry_over()
            return
        end if

        if (mat_in_row) then
            select case (command)
            case (']')
                if (mat_count == 0) then
                    call matrix_abandoned('] ??? empty row')
                else if (mat_nrows > 0 .and. mat_count /= mat_ncols) then
                    call matrix_abandoned('] ??? ragged matrix')
                else
                    mat_ncols  = mat_count
                    mat_nrows  = mat_nrows + 1
                    mat_in_row = .false.
                end if
                ! The bracket that closes a single row closes the matrix
                if (mat_entry .and. mat_flat .and. .not. mat_in_row) call matrix_finish()
            case ('[')
                call matrix_abandoned('[ ??? inside a row')
            case default
                if (read_element(command, z)) then
                    call keep_element(z)
                else
                    call matrix_abandoned(command//' ??? not a number')
                end if
            end select
        else
            select case (command)
            case ('[')
                mat_in_row = .true.
                mat_count  = 0
            case (']')
                if (mat_nrows == 0) then
                    call matrix_abandoned('] ??? empty matrix')
                else
                    call matrix_finish()
                end if
            case default
                if (mat_nrows > 0) then
                    call matrix_abandoned(command//' ??? outside a row')
                else if (read_element(command, z)) then
                    ! An element straight after the opening bracket: one row
                    mat_flat   = .true.
                    mat_in_row = .true.
                    call keep_element(z)
                else
                    call matrix_abandoned(command//' ??? not a number')
                end if
            end select
        end if
    end subroutine matrix_token

    ! The closing bracket: the matrix goes on the stack
    subroutine matrix_finish()
        type(rpn_t) :: m
        ! Kept row after row: the transpose of how reshape fills
        call m%set_matrix(transpose(reshape(mat_buf(1:mat_n), [mat_ncols, mat_nrows])))
        call stack%push(m)
        call matrix_entry_over()
    end subroutine matrix_finish

    subroutine keep_element(z)
        complex(8), intent(in)  :: z
        complex(8), allocatable :: bigger(:)
        if (mat_n == size(mat_buf)) then
            allocate(bigger(2*mat_n))
            bigger(1:mat_n) = mat_buf
            call move_alloc(bigger, mat_buf)
        end if
        mat_n = mat_n + 1
        mat_buf(mat_n) = z
        mat_count = mat_count + 1
    end subroutine keep_element

    ! +1 for a token that opens a bracket or a brace, -1 for one that closes
    pure integer function bracket_step(token) result(step)
        character(*), intent(in) :: token
        step = 0
        if (len(token) == 0) return
        if (scan(token(1:1), '[{') > 0) step = 1
        if (scan(token(1:1), ']}') > 0) step = -1
    end function bracket_step

    ! A mistake: report it and pass over the rest. The brackets open are
    ! the matrix's own and, between a row's own brackets, the row's; a
    ! bracket that was the mistake counts as well.
    subroutine matrix_abandoned(reason)
        character(*), intent(in) :: reason
        mat_skip = merge(2, 1, mat_in_row .and. .not. mat_flat) + bracket_step(reason)
        call report_error(reason)
        if (mat_skip == 0) call matrix_entry_over()
    end subroutine matrix_abandoned

    subroutine matrix_entry_over()
        mat_entry   = .false.
        mat_flat    = .false.
        mat_skip    = 0
        in_sequence = 0
    end subroutine matrix_entry_over

    ! An element of a matrix as typed: a number, a constant, or in complex
    ! mode (re,im)
    function read_element(text, z) result(ok)
        character(*), intent(in) :: text
        complex(8), intent(out)  :: z
        logical :: ok
        real(8) :: re, im
        integer :: n, sep

        z  = 0
        re = 0
        im = 0
        n  = len_trim(text)
        ok = read_number(text, re)
        if (.not. ok) then
            ok = constants%contains(text)
            if (ok) re = constants%get_value(text)
        end if
        if (.not. ok .and. complex_mode .and. n >= 5) then
            if (text(1:1) == '(' .and. text(n:n) == ')') then
                sep = index(text, value_separator())
                if (sep > 2 .and. sep < n - 1) then
                    ok = read_number(text(2:sep-1), re)
                    if (ok) ok = read_number(text(sep+1:n-1), im)
                end if
            end if
        end if
        if (ok) z = cmplx(re, im, 8)
    end function read_element

    subroutine invoke_binary(action, command)
        procedure(binary_f), pointer, intent(in) :: action
        character(*), intent(in) :: command
        type(rpn_t) :: us, zs
        logical :: is_cart, real_in

        if (.not. require_operands(2, command)) return
        zs = stack%pop()
        if (complex_mode) then
            is_cart = zs%is_cartesian()
            if (.not. is_cart) then
                zs = to_cartesian(zs)
            end if
            us = stack%peek(1)
            if (.not. us%is_cartesian()) then
                us = to_cartesian(us)
                ! Either operand being polar keeps the result polar
                is_cart = .false.
            end if
            us = action(us,zs)
            if (.not. is_cart) then
                us = to_polar(us)
            end if
            call stack%set(us)
        else
            us = stack%peek(1)
            real_in = us%is_real() .and. zs%is_real()
            us = action(us,zs)
            call stack%set(us)
            if (real_in) call note_hidden_part(command, us)
        end if
    end subroutine invoke_binary

    ! Unit command: x (in unit `command`) becomes its metric value, in place.
    ! Complex mode mirrors invoke_unary: a polar x is converted on its
    ! cartesian value and returned polar.
    subroutine apply_unit(command)
        character(*), intent(in) :: command
        type(quantity_t) :: q
        type(rpn_t)      :: z
        complex(8)       :: old, w
        logical          :: is_cart
        character(len=:), allocatable :: s_old, s_new

        if (.not. require_operands(1, command)) return
        q = convert_unit(command, 0.0d0, unit_to)
        if (.not. q%ok()) then
            call report_error(command//' ??? '//q%reason())
            return
        end if
        z = stack%peek(1)
        if (complex_mode) then
            is_cart = z%is_cartesian()
            if (.not. is_cart) then
                z = to_cartesian(z)
            end if
            old = z%get_value()
            w = convert_unit_c(command, old, unit_to)
            call z%set_value(w)
            if (.not. is_cart) then
                z = to_polar(z)
            end if
        else
            old = z%get_value()
            q = convert_unit(command, old%re, unit_to)
            w = cmplx(q%value, old%im, 8)
            call z%set_value(w)
        end if
        call stack%set(z)

        ! Confirm only a real conversion (in complex mode both parts are checked)
        if (interactive .and. old%im == 0 .and. w%im == 0) then
            q = convert_unit(command, old%re, unit_to)
            call to_string(old%re, s_old)
            call to_string(q%value, s_new)
            write(6,'(a)') s_old//' '//command//' = '//s_new//' '//q%label()
        end if
    end subroutine apply_unit

    ! 'to name': the metric unit that name's kind converts to from now on
    subroutine set_to(name)
        character(*), intent(in) :: name
        logical :: ok
        call unit_to%set(name, ok)
        if (.not. ok) call report_error('to '//name//' ??? unknown unit')
    end subroutine set_to

    ! End of a line or argument: a 'to' with nothing after it shows the
    ! targets
    subroutine end_pending_to()
        if (.not. pending_to) return
        pending_to = .false.
        write(6,'(a)') 'to '//unit_to%names()
    end subroutine end_pending_to

    subroutine invoke_unary(action, command)
        procedure(unary_f), pointer, intent(in) :: action
        character(*), intent(in) :: command
        logical :: is_cart, real_in
        type(rpn_t) :: z
        if (matrix_function(action, command)) return
        if (.not. require_operands(1, command)) return
        if (complex_mode) then
            z = stack%peek(1)
            is_cart = z%is_cartesian()
            if (.not. is_cart) then
                z = to_cartesian(z)
            end if
            z = action(z)
            if (.not. is_cart) then
                z = to_polar(z)
            end if
            call stack%set(z)
        else
            z = stack%peek(1)
            real_in = z%is_real()
            z = action(z)
            call stack%set(z)
            if (real_in) call note_hidden_part(command, z)
        end if
    end subroutine invoke_unary

    ! Real mode shows only the real part: say so when an operation on real
    ! values gives a complex result (-4 sqrt, 2 asin), on interactive lines
    ! only, like the unit confirmations, so scripted output is unchanged.
    ! The value keeps its imaginary part.
    subroutine note_hidden_part(command, z)
        character(*), intent(in) :: command
        type(rpn_t), intent(in)  :: z
        complex(8) :: w
        character(len=:), allocatable :: s_re, s_im
        if (.not. interactive) return
        w = z%get_value()
        if (abs(w%im) <= eps*abs(w%re)) return
        call to_string(w%re, s_re)
        call to_string(w%im, s_im)
        write(6,'(a)') command//' gives ('//s_re//value_separator()//s_im// &
                       '): complex, real mode shows the real part'
    end subroutine note_hidden_part

    ! x is the divisor of / and 1/: zero is an error, the stack unchanged
    ! (polar zero has modulus 0 whatever its angle)
    function divisor_is_zero(command) result(r)
        character(*), intent(in) :: command
        logical :: r
        type(rpn_t) :: z
        complex(8)  :: w
        z = stack%peek(1)
        w = z%get_value()
        if (z%is_cartesian()) then
            r = w == (0.0d0, 0.0d0)
        else
            r = w%re == 0
        end if
        if (r) call report_error(command//' ??? division by zero')
    end function divisor_is_zero

end submodule calc_state_sm
