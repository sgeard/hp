! Part of the calculator (calc_state): the state's own procedures: starting,
! the modes, showing the stack, one token at a time (apply_command), errors,
! undo, and the checks and calls every command shares.
submodule (calc_state) calc_state_sm
    use hp_program, only: step_kind, needs_label, STEP_RTN, STEP_STOP
    implicit none

contains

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
        call constants%set('π',pi)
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
        ! The results of a list that nothing followed
        if (stats_pending) call print_stats()
        stats_pending = .false.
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

    module subroutine set_fin_mode(on)
        logical, intent(in) :: on
        fin_mode = on
        if (on) call set_int_display(.false.)
    end subroutine set_fin_mode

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

        ! A list just closed keeps the stack from being shown under its
        ! summary, but only until something more is asked for
        if (in_sequence == 2) then
            select case (command)
            case ('=', 'q', 'quit')
            case default
                in_sequence   = 0
                stats_pending = .false.
            end select
        end if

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

        ! undo is of what was typed: a token here may change the stack or the
        ! data, so what they are now is noted first
        select case (command)
        case ('undo', '←')
            call undo_last(command)
            return
        end select
        call note_state()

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

    module subroutine clear_latches()
        err_flag  = .false.
        skip_next = .false.
        if (allocated(call_label)) deallocate(call_label)
    end subroutine clear_latches

    ! Every ??? report comes through here, so a running program knows that
    ! its step failed
    module subroutine report_error(text)
        character(*), intent(in) :: text
        write(6,'(a)') text
        err_flag = .true.
    end subroutine report_error

    ! One token for the calculator. No command may leave an Infinity or a
    ! NaN on the stack (1e308 10 *, 0 ln, 171 !): such a result is refused
    ! and the stack put back as it was.
    module subroutine apply_calc(command, ok)
        character(*), intent(in) :: command
        logical, intent(out)     :: ok
        type(stack_t)        :: held
        held = stack
        call calc_token(command, ok)
        ! Refused only when the command made a sound stack unsound: were an
        ! Infinity ever to reach the stack by some other way, drop and cl
        ! must still be there to remove it
        if (stack%finite() .or. .not. held%finite()) return
        stack = held
        call report_error(command//' ??? out of range')
    end subroutine apply_calc

    ! The data of the statistics and their results as they are now
    function data_now() result(d)
        type(data_t) :: d
        d%n     = n_seq
        d%is_x  = seq_is_x
        d%stats = stats
        d%stale = stats_stale
        allocate(d%x(n_seq), d%y(0))
        if (n_seq == 0) return
        d%x = x_seq(1:n_seq)
        if (.not. seq_is_x) d%y = y_seq(1:n_seq)
    end function data_now

    subroutine restore_data(d)
        type(data_t), intent(in) :: d
        n_seq    = d%n
        seq_is_x = d%is_x
        stats    = d%stats
        stats_stale = d%stale
        x_seq    = d%x
        y_seq    = d%y
    end subroutine restore_data

    function same_data(d, e) result(r)
        type(data_t), intent(in) :: d, e
        logical :: r
        r = d%n == e%n .and. (d%is_x .eqv. e%is_x) .and. d%stats%size() == e%stats%size() &
            .and. size(d%y) == size(e%y)
        if (r) r = all(d%x == e%x)
        if (r) r = all(d%y == e%y)
    end function same_data

    ! A token is about to be applied. If the stack or the data are not as
    ! they were when the last one was, that one changed them, and what they
    ! were then is what undo puts back.
    subroutine note_state()
        type(data_t) :: now
        now = data_now()
        if (was_set) then
            if (.not. (stack%same(was_stack) .and. same_data(now, was_data))) then
                before_stack = was_stack
                before_data  = was_data
                before_set   = .true.
            end if
        end if
        was_stack = stack
        was_data  = now
        was_set   = .true.
    end subroutine note_state

    ! 'undo' (or ←): the stack and the data as they were before the last
    ! token that changed them. It goes back one step only.
    subroutine undo_last(command)
        character(*), intent(in) :: command
        logical :: changed
        call note_state()
        if (.not. before_set) then
            call report_error(command//' ??? nothing to undo')
            return
        end if
        changed = .not. same_data(was_data, before_data)
        stack = before_stack
        call restore_data(before_data)
        before_set = .false.
        was_stack  = stack
        was_data   = before_data
        if (interactive .and. changed) call print_total()
    end subroutine undo_last

    module function cartesian_value(z) result(w)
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
    module function require_operands(n, command, matrix_ok) result(r)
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
    module function require_matrix(command) result(r)
        character(*), intent(in) :: command
        logical :: r
        type(rpn_t) :: z
        r = require_operands(1, command, matrix_ok=.true.)
        if (.not. r) return
        z = stack%peek(1)
        r = z%is_matrix()
        if (.not. r) call report_error(command//' ??? needs a matrix')
    end function require_matrix

    ! A function of y and x. In either mode a value in polar form is worked
    ! on in cartesian form, and either operand being polar makes the result
    ! polar. x is left in place until the result is known to be allowed.
    module subroutine invoke_binary(action, command)
        procedure(binary_f), pointer, intent(in) :: action
        character(*), intent(in) :: command
        type(rpn_t) :: us, zs
        logical :: is_cart, was_real

        if (.not. require_operands(2, command)) return
        zs = stack%peek(1)
        us = stack%peek(2)
        is_cart = zs%is_cartesian()
        if (.not. is_cart) then
            zs = to_cartesian(zs)
        end if
        if (.not. us%is_cartesian()) then
            us = to_cartesian(us)
            is_cart = .false.
        end if
        was_real = us%is_real() .and. zs%is_real()
        us = action(us,zs)
        if (complex_refused(was_real, us, command)) return
        call plain_zeros(us)
        if (.not. is_cart) then
            us = to_polar(us)
        end if
        zs = stack%pop()
        call stack%set(us)
    end subroutine invoke_binary

    ! A part of z that is zero is made +0. A -0 (from negating or
    ! conjugating a real number) cannot be seen, but puts the value on the
    ! other side of a branch cut: the square root of -4-0i is -2i.
    subroutine plain_zeros(z)
        type(rpn_t), intent(inout) :: z
        complex(8) :: v
        if (z%is_matrix()) return
        v = z%get_value()
        if (v%re == 0) v%re = abs(v%re)
        if (v%im == 0) v%im = abs(v%im)
        call z%set_value(v)
    end subroutine plain_zeros

    ! rres, in real mode: the result z of operands that were all real may
    ! not be complex. An imaginary part that is rounding beside the real
    ! part (or beside 1) is dropped; any other is refused, the error
    ! reported, and the caller leaves the stack as it was.
    function complex_refused(was_real, z, command) result(refused)
        logical, intent(in)        :: was_real
        type(rpn_t), intent(inout) :: z
        character(*), intent(in)   :: command
        logical :: refused
        complex(8) :: v

        refused = .false.
        if (.not. real_only()) return
        if (.not. was_real) return
        if (z%is_matrix()) return
        v = z%get_value()
        if (v%im == 0) return
        if (abs(v%im) <= eps*max(abs(v%re), 1.0d0)) then
            call z%set_value(cmplx(v%re, 0, 8))
        else
            refused = .true.
            call report_error(command//' ??? complex result')
        end if
    end function complex_refused

    ! Whether a complex result of real operands is to be refused
    module function real_only() result(r)
        logical :: r
        r = real_results .and. .not. complex_mode
    end function real_only

    ! Finance mode: the result of an arithmetic step, now in x, keeps its
    ! 15 decimal digits and loses the binary residue beyond them
    module subroutine fin_tidy_x()
        if (fin_mode .and. .not. err_flag) call tidy(1, CLEAN)
    end subroutine fin_tidy_x

    ! A function of x. In either mode a value in polar form is worked on in
    ! cartesian form and the result put back in polar form.
    module subroutine invoke_unary(op, command)
        integer, intent(in)      :: op   !! a row of the function table
        character(*), intent(in) :: command
        logical :: is_cart, was_real
        type(rpn_t) :: z
        if (matrix_function(op, command)) return
        if (.not. require_operands(1, command)) return
        z = stack%peek(1)
        is_cart = z%is_cartesian()
        if (.not. is_cart) then
            z = to_cartesian(z)
        end if
        was_real = z%is_real()
        z = apply_function(op, z)
        if (complex_refused(was_real, z, command)) return
        call plain_zeros(z)
        if (.not. is_cart) then
            z = to_polar(z)
        end if
        call stack%set(z)
    end subroutine invoke_unary

    ! x is the divisor of / and 1/: zero is an error, the stack unchanged
    ! (polar zero has modulus 0 whatever its angle)
    module function divisor_is_zero(command) result(r)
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
