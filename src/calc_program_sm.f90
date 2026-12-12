! Part of the calculator (calc_state): programs: recording, listing, running
! and stepping; solve and integ; tests, counters, labels and the memories.
submodule (calc_state) calc_program_sm
    use hp_program, only: step_t, step_word, STEP_CALC, STEP_LBL, STEP_GTO, STEP_GSB, &
                          STEP_RTN, STEP_STOP, STEP_SOLVE, STEP_INTEG, PC_NEXT, PC_SKIP, &
                          PC_JUMP, PC_CALL, PC_RETURN
    use hp_sys, only: input_waiting
    use hp_solve, only: solver_t, integrator_t
    implicit none

    ! solve and integ inside the function of another, at most this deep
    integer, parameter :: MAX_FN_DEPTH = 8

contains

    ! A word and its label ('lbl name', 'gto name', 'gsb name', 'solve name',
    ! 'integ name'), recorded or from the keyboard, or 'at place'
    module subroutine apply_control(kind, name, ok)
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
        if (name /= INDIRECT) then
            if (.not. is_label_name(name)) then
                call report_error(control_word(kind)//' '//name//' ??? a label starts with .')
                return
            end if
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
        type(stack_t)        :: saved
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
        ! A function that solves or integrates itself would call without end
        if (fn_depth >= MAX_FN_DEPTH) then
            call report_error(what//' ??? nested too deep')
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
        ! The results pass the same test as any other (apply_calc is not on
        ! this path)
        if (.not. stack%finite() .and. saved%finite()) then
            stack = saved
            good  = .false.
            call report_error(what//' ??? out of range')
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

    module subroutine record_step(kind, text)
        integer, intent(in)      :: kind
        character(*), intent(in) :: text
        integer :: stat
        call prog%record(kind, text, stat)
        if (stat /= 0) call report_error('lbl '//text//' ??? label exists')
    end subroutine record_step

    ! End of a line or argument: 'lbl', 'gto' or 'gsb' with nothing after it
    module subroutine end_pending_ctl()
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
    module subroutine delete_step()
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
    module subroutine single_step(command, ok)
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
    module subroutine show_recording()
        if (prog%at() == 0) then
            write(6,'(a)') 'prgm 000'
        else
            write(6,'(a)') 'prgm '//prog%line(prog%at())
        end if
    end subroutine show_recording

    ! While recording, the step at the edit pointer is marked
    module subroutine list_program()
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
    module subroutine send_listing()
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
    recursive module subroutine run_program(ok, single, base)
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

    ! A test: x against 0 or against y. Nothing on the stack changes; when
    ! the test is false the next step of a running program is skipped. Real
    ! mode compares the real parts, as it shows them. Complex mode compares
    ! whole values for = and !=, and the real parts for the ordered tests.
    module subroutine apply_test(command)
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
    module subroutine apply_counter(command, m)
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
    module function memory_named(spec, command, m) result(ok)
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

    ! A label is a dot and its name, so that it can never be taken for a
    ! word of the calculator's own
    pure function is_label_name(name) result(r)
        character(*), intent(in) :: name
        logical :: r
        r = .false.
        if (len(name) > 1) r = name(1:1) == '.'
    end function is_label_name

    ! The label a 'gto' or 'gsb' names: as written, or for '(i)' the dot and
    ! the number in the index memory
    function label_named(name) result(label)
        character(*), intent(in) :: name
        character(len=:), allocatable :: label
        if (name == INDIRECT) then
            label = '.'//index_name()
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
        if (name == INDIRECT) text = text//' .'//index_name()
    end function no_such_label

    ! A memory that a command is to do arithmetic in must hold a number
    module function memory_is_number(m, command) result(r)
        integer, intent(in)      :: m
        character(*), intent(in) :: command
        logical :: r
        r = .not. mem(m)%is_matrix()
        if (.not. r) call report_error(command//' ??? not for a matrix')
    end function memory_is_number

end submodule calc_program_sm
