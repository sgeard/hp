! Part of the calculator (calc_state): values: reading what is typed,
! rounding, the angle mode and units.
submodule (calc_state) calc_value_sm
    use hp_maths, only: r_decimal_clean, r_decimal_round
    use hp_units, only: quantity_t, convert_unit, convert_unit_c, is_real_literal
    implicit none

contains

    module subroutine toggle_degrees_mode(new_mode)
        logical, intent(in) :: new_mode
        integer    :: i

        ! Only do something if the modes are different
        if (new_mode .eqv. degrees_mode) return

        degrees_mode = .not. degrees_mode

        ! Convert all polar complex numbers
        ! 1) In the stack, and in the copies of it that undo keeps: they are
        ! the same values, and left alone they would come back with an angle
        ! in the other unit (and the change of unit would pass for the last
        ! calculation, which undo would then put back instead)
        call update_stack_angles(stack)
        if (was_set)    call update_stack_angles(was_stack)
        if (before_set) call update_stack_angles(before_stack)

        ! 2) in memory
        do i=lbound(mem,1),ubound(mem,1)
            call update_angle_unit(mem(i))
        end do

    end subroutine toggle_degrees_mode

    subroutine update_stack_angles(stk)
        type(stack_t), intent(inout)    :: stk
        integer     :: i
        type(rpn_t) :: rz
        do i=1,stk%get_size()
            rz = stk%peek(i)
            call update_angle_unit(rz)
            call stk%set(rz,i)
        end do
    end subroutine update_stack_angles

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
    module function read_number(text, x) result(ok)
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

    ! A real number as typed, or a constant by name
    function read_real(text, x) result(ok)
        character(*), intent(in) :: text
        real(8), intent(inout)   :: x
        logical :: ok
        ok = read_number(text, x)
        if (ok) return
        if (len(text) == 0) return
        ok = constants%contains(text)
        if (ok) x = constants%get_value(text)
    end function read_real

    ! A value as typed. Cartesian: a number or a constant, i, bi, a+bi,
    ! (re,im). Polar, the angle in the current unit: r∠θ or r<θ, (r,θ)p.
    ! In comma mode the parts of a pair are separated by ';'.
    module function read_value(text, z, is_cart) result(ok)
        character(*), intent(in) :: text
        complex(8), intent(out)  :: z
        logical, intent(out)     :: is_cart
        logical :: ok
        character(*), parameter :: ANGLE = '∠', ASCII_ANGLE = '<'
        real(8) :: a, b
        integer :: n, sep, width

        z = 0
        a = 0
        b = 0
        is_cart = .true.
        n = len_trim(text)
        form: block
            ok = read_real(text(1:n), a)
            if (ok) exit form
            if (n == 0) exit form
            if (text(1:1) == '(') then
                ok = read_pair(text(1:n), a, b, is_cart)
                exit form
            end if
            sep = index(text(1:n), ANGLE)
            width = len(ANGLE)
            if (sep == 0) then
                sep = index(text(1:n), ASCII_ANGLE)
                width = len(ASCII_ANGLE)
            end if
            if (sep > 0) then
                is_cart = .false.
                ok = read_real(text(1:sep-1), a)
                if (ok) ok = read_real(text(sep+width:n), b)
                exit form
            end if
            if (text(n:n) == 'i') ok = read_imaginary(text(1:n-1), a, b)
        end block form
        if (ok) then
            z = cmplx(a, b, 8)
        else
            is_cart = .true.
        end if
    end function read_value

    ! (a,b) or (a,b)p: the parts are numbers or constants
    function read_pair(text, a, b, is_cart) result(ok)
        character(*), intent(in) :: text
        real(8), intent(inout)   :: a, b
        logical, intent(out)     :: is_cart
        logical :: ok
        integer :: last, sep

        ok = .false.
        last = len(text)
        is_cart = text(last:last) /= 'p'
        if (.not. is_cart) last = last - 1
        if (last < 5) return
        if (text(last:last) /= ')') return
        sep = index(text, value_separator())
        if (sep < 3 .or. sep > last - 2) return
        ok = read_real(text(2:sep-1), a)
        if (ok) ok = read_real(text(sep+1:last-1), b)
    end function read_pair

    ! What stands before the i of bi or a+bi. The sign that starts the
    ! imaginary part is the last one that is not the sign of an exponent
    ! (1e+2i is 100i); with no coefficient, i counts once.
    function read_imaginary(body, a, b) result(ok)
        character(*), intent(in) :: body
        real(8), intent(inout)   :: a, b
        logical :: ok
        integer :: p, n
        real(8) :: sgn

        n = len(body)
        a = 0
        p = n
        split: do
            if (p <= 1) exit split
            if (scan(body(p:p), '+-') == 1) then
                if (.not. exponent_sign(body, p)) exit split
            end if
            p = p - 1
        end do split
        if (p > 1) then
            ok = read_real(body(1:p-1), a)
            if (.not. ok) return
        else
            p = 1
        end if

        sgn = 1
        if (p <= n) then
            if (scan(body(p:p), '+-') == 1) then
                if (body(p:p) == '-') sgn = -1
                p = p + 1
            end if
        end if
        if (p > n) then
            b = sgn
            ok = .true.
            return
        end if
        ok = scan(body(p:p), '+-') == 0
        if (ok) ok = read_real(body(p:n), b)
        if (ok) b = sgn*b
    end function read_imaginary

    ! True if the sign at p belongs to an exponent: it follows an e that
    ! follows a digit or the decimal mark
    pure function exponent_sign(body, p) result(r)
        character(*), intent(in) :: body
        integer, intent(in)      :: p
        logical :: r
        r = .false.
        if (p < 3) return
        if (scan(body(p-1:p-1), 'eE') == 0) return
        r = scan(body(p-2:p-2), '0123456789.,') == 1
    end function exponent_sign

    ! Stack level `level` with every number in it rounded (see tidied)
    module subroutine tidy(level, places)
        integer, intent(in) :: level, places
        type(rpn_t) :: zs
        zs = stack%peek(level)
        call tidy_value(zs, places)
        call stack%set(zs, level)
    end subroutine tidy

    module subroutine tidy_value(zs, places)
        type(rpn_t), intent(inout) :: zs
        integer, intent(in)        :: places
        if (zs%is_matrix()) then
            call zs%set_matrix(tidied(zs%get_matrix(), places))
        else
            call zs%set_value(tidied(zs%get_value(), places))
        end if
    end subroutine tidy_value

    ! Both parts of z rounded to `places` decimal places, or with CLEAN to
    ! their 15 significant digits
    elemental module function tidied(z, places) result(w)
        complex(8), intent(in) :: z
        integer, intent(in)    :: places
        complex(8) :: w
        if (places == CLEAN) then
            w = cmplx(r_decimal_clean(z%re), r_decimal_clean(z%im), 8)
        else
            w = cmplx(r_decimal_round(z%re, places), r_decimal_round(z%im, places), 8)
        end if
    end function tidied

    ! abs, the parts of a number (re, im, arg) and the rounding commands
    ! (int, rem, nint, floor, ceil): x alone, or every element of a matrix.
    ! The rounding commands work on the real and the imaginary part alike,
    ! so a real value and a complex one with no imaginary part give the same
    ! answer; this holds in real mode too, where an imaginary part is
    ! hidden, not absent. A polar x is taken as its cartesian value: the
    ! rounded result is returned polar, abs and the parts are plain reals.
    module subroutine apply_whole(command)
        character(*), intent(in) :: command
        type(rpn_t) :: zs
        complex(8)  :: z
        logical :: is_cart
        if (.not. require_operands(1, command, matrix_ok=.true.)) return
        zs = stack%peek(1)
        if (zs%is_matrix()) then
            call zs%set_matrix(whole(zs%get_matrix(), command))
        else
            is_cart = zs%is_cartesian()
            if (.not. is_cart) zs = to_cartesian(zs)
            z = zs%get_value()
            ! The conversion from polar leaves 3 as 2.9999999999999996:
            ! round on the 15 digits it is good for
            if (.not. is_cart) z = tidied(z, CLEAN)
            call zs%set_value(whole(z, command), is_cartesian=.true.)
            if (.not. is_cart .and. is_rounding(command)) zs = to_polar(zs)
        end if
        call stack%set(zs, 1)
    end subroutine apply_whole

    pure function is_rounding(command) result(r)
        character(*), intent(in) :: command
        logical :: r
        select case(command)
        case('int','rem','nint','floor','ceil')
            r = .true.
        case default
            r = .false.
        end select
    end function is_rounding

    ! arg is the principal angle in the current angle unit; that of 0 is 0
    elemental function whole(z, command) result(w)
        complex(8), intent(in)   :: z
        character(*), intent(in) :: command
        complex(8) :: w
        select case(command)
        case('abs')
            w = cmplx(abs(z), 0, 8)
        case('re')
            w = cmplx(z%re, 0, 8)
        case('im')
            w = cmplx(z%im, 0, 8)
        case('arg')
            w = 0
            if (z /= 0) w = cmplx(atan2(z%im, z%re)*merge(to_deg, 1.0d0, degrees_mode), 0, 8)
        case default
            w = cmplx(whole_part(z%re, command), whole_part(z%im, command), 8)
        end select
    end function whole

    ! One part rounded. Worked from aint and anint, not the integer
    ! intrinsics, so that a value beyond the integers is safe.
    elemental function whole_part(x, command) result(r)
        real(8), intent(in)      :: x
        character(*), intent(in) :: command
        real(8) :: r
        real(8) :: t
        t = aint(x)
        select case(command)
        case('int')
            r = t
        case('rem')
            r = x - t
        case('floor')
            r = merge(t - 1, t, x < t)
        case('ceil')
            r = merge(t + 1, t, x > t)
        case default
            ! nint: the nearest whole number, an exact .5 tie going to the
            ! even neighbour
            r = anint(x)
            if (abs(x - t) == 0.5d0 .and. mod(abs(r), 2.0d0) == 1) r = r - sign(1.0d0, r)
        end select
    end function whole_part

    ! split: the whole part of x stays in x and the fraction goes to y. Two
    ! results leave no room for an imaginary part, so the value must be real.
    module subroutine apply_split(command)
        character(*), intent(in) :: command
        type(rpn_t) :: zs
        complex(8)  :: z
        if (.not. require_operands(1, command)) return
        zs = stack%peek(1)
        if (.not. zs%is_cartesian()) zs = to_cartesian(zs)
        z = zs%get_value()
        if (z%im /= 0) then
            call report_error(command//' ??? needs a real value')
            return
        end if
        zs = stack%pop()
        call stack%push(whole_part(z%re, 'rem'))
        call stack%push(whole_part(z%re, 'int'))
    end subroutine apply_split

    ! y mod x for two real values: what is left of y after taking away whole
    ! multiples of x, with the sign of x (-7 3 mod is 2), as on the HP-42S
    ! Finance mode works as its arithmetic does: y/x, the multiples taken away
    ! and what is left each keep 15 decimal digits, so 0.3 0.1 mod is 0
    module subroutine apply_mod(command)
        character(*), intent(in) :: command
        type(rpn_t) :: us, zs
        complex(8)  :: y, x
        real(8)     :: r
        if (.not. require_operands(2, command)) return
        zs = stack%peek(1)
        us = stack%peek(2)
        if (.not. zs%is_real()) then
            call report_error(command//' ??? needs two real values')
            return
        end if
        if (.not. us%is_real()) then
            call report_error(command//' ??? needs two real values')
            return
        end if
        if (divisor_is_zero(command)) return
        x = zs%get_value()
        y = us%get_value()
        zs = stack%pop()
        if (fin_mode) then
            r = r_decimal_clean(y%re - r_decimal_clean(whole_part(r_decimal_clean(y%re/x%re), 'floor')*x%re))
        else
            ! mod and a step, not modulo: ifx loses its accuracy for a
            ! large y (1e16 3 mod gave 0)
            r = mod(y%re, x%re)
            if (r /= 0 .and. (r < 0 .neqv. x%re < 0)) r = r + x%re
        end if
        call us%set_value(cmplx(r, 0, 8), is_cartesian=.true.)
        call stack%set(us)
    end subroutine apply_mod

    ! Unit command: x (in unit `command`) becomes its metric value, in place.
    ! Complex mode mirrors invoke_unary: a polar x is converted on its
    ! cartesian value and returned polar.
    module subroutine apply_unit(command)
        character(*), intent(in) :: command
        type(quantity_t) :: q
        type(rpn_t)      :: z
        complex(8)       :: old, w
        logical          :: is_cart
        character(len=:), allocatable :: s_old, s_new

        call unit_to%set_angle(degrees_mode)
        if (.not. require_operands(1, command)) return
        z = stack%peek(1)
        is_cart = z%is_cartesian() .or. .not. complex_mode
        if (.not. is_cart) z = to_cartesian(z)
        old = z%get_value()
        ! The real part converted: it says whether the unit can be
        ! converted, and is the answer when x is real
        q = convert_unit(command, old%re, unit_to)
        if (.not. q%ok()) then
            call report_error(command//' ??? '//q%reason())
            return
        end if
        if (complex_mode) then
            w = convert_unit_c(command, old, unit_to)
        else
            w = cmplx(q%value, old%im, 8)
        end if
        call z%set_value(w)
        if (.not. is_cart) z = to_polar(z)
        call stack%set(z)

        ! Confirm only a real conversion (in complex mode both parts are checked)
        if (interactive .and. old%im == 0 .and. w%im == 0) then
            call to_string(old%re, s_old)
            call to_string(q%value, s_new)
            if (abs(q%value) <= huge(q%value)) write(6,'(a)') s_old//' '//command//' = '//s_new//' '//q%label()
        end if
    end subroutine apply_unit

    ! 'to name': the metric unit that name's kind converts to from now on
    module subroutine set_to(name)
        character(*), intent(in) :: name
        logical :: ok
        call unit_to%set(name, ok)
        if (.not. ok) call report_error('to '//name//' ??? unknown unit')
    end subroutine set_to

    ! End of a line or argument: a 'to' with nothing after it shows the
    ! targets
    module subroutine end_pending_to()
        if (.not. pending_to) return
        pending_to = .false.
        write(6,'(a)') 'to '//unit_to%names()
    end subroutine end_pending_to

end submodule calc_value_sm
