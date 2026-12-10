! Implementation code for stack
submodule (rpn_stack) stack_sm
    use numerical
    use AVD, T1=>avd_d1

    use iso_fortran_env, only: output_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none

    ! See rpn_stack.f90: gfortran/flang self-select the fixed-size (non-PDT)
    ! implementation from the compiler's own predefined macro.
#if (defined(__GFORTRAN__) || defined(__flang__)) && !defined(NO_PDT)
#   define NO_PDT
#endif

#ifdef NO_PDT
#   define STACK_SIZE_TYPE stack_t
#else
#   define STACK_SIZE_TYPE stack_t(*)
#endif

contains

    module subroutine set_legend_stackt(stk, legend)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        character(len=2), intent(in)     :: legend(:)
        stk%legend = legend
    end subroutine set_legend_stackt

    module function get_size_stackt(stk) result(r)
        class(STACK_SIZE_TYPE), intent(in) :: stk
        integer :: r
        r = stk%high_water
    end function get_size_stackt

    module function same_stackt(stk, other) result(r)
        class(STACK_SIZE_TYPE), intent(in) :: stk, other
        logical :: r
        integer :: i
        r = stk%high_water == other%high_water
        do i = 1, stk%high_water
            if (.not. r) exit
            r = same_value(stk%sdata(i), other%sdata(i))
        end do
    end function same_stackt

    ! No level holds an Infinity or a NaN, in either part of a number or in
    ! any element of a matrix
    module function finite_stackt(stk) result(r)
        class(STACK_SIZE_TYPE), intent(in) :: stk
        logical :: r
        integer :: i
        r = .true.
        levels: do i = 1, stk%high_water
            associate (v => stk%sdata(i))
                r = ieee_is_finite(v%zdata%re)
                if (r) r = ieee_is_finite(v%zdata%im)
                if (r .and. allocated(v%mat)) then
                    r = all(ieee_is_finite(real(v%mat, 8)))
                    if (r) r = all(ieee_is_finite(aimag(v%mat)))
                end if
            end associate
            if (.not. r) exit levels
        end do levels
    end function finite_stackt

    ! Two values that are the same in every part
    pure function same_value(a, b) result(r)
        type(rpn_t), intent(in) :: a, b
        logical :: r
        r = a%zdata == b%zdata .and. (a%is_cart .eqv. b%is_cart) .and. &
            (allocated(a%mat) .eqv. allocated(b%mat))
        if (.not. r) return
        if (.not. allocated(a%mat)) return
        r = all(shape(a%mat) == shape(b%mat))
        if (r) r = all(a%mat == b%mat)
    end function same_value

    module subroutine print_stackt(stk, ve_mode)
        class(STACK_SIZE_TYPE), intent(in) :: stk
        logical, intent(in)           :: ve_mode
        integer :: i
        if (ve_mode) then
            do i=stk%high_water,1,-1
                write(output_unit,fmt='(a)',advance='no') stk%legend(i)//' '
                write(output_unit,'(dt(1))') stk%sdata(i)
            end do
        else
            write(6,fmt='(dt)') stk%sdata(1)
        end if
    end subroutine print_stackt
    
    module subroutine push_stackt(stk, z)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        type(rpn_t) :: z
        integer :: i
        do i=stk%ssize,2,-1
            stk%sdata(i) = stk%sdata(i-1)
        end do
        stk%sdata(1) = z
        if (stk%high_water < stk%ssize) &
            stk%high_water = stk%high_water + 1
    end subroutine push_stackt
    
    module subroutine push_r_stackt(stk, x)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        real(8) :: x
        type(rpn_t) :: z
        z = rpn_t(cmplx(x,0.0d0,8))
        call stk%push_stackt(z)
    end subroutine push_r_stackt
    
    module subroutine push_all_stackt(stk, z, is_cart)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        complex(8), intent(in) :: z
        logical, intent(in), optional :: is_cart
        integer :: i
        do i=stk%ssize,2,-1
            stk%sdata(i) = stk%sdata(i-1)
        end do
        if (present(is_cart)) then
            call stk%set(rpn_t(z,is_cart))
        else
            call stk%set(rpn_t(z))
        end if
        if (stk%high_water < stk%ssize) &
            stk%high_water = stk%high_water + 1
    end subroutine push_all_stackt

    module subroutine set_stackt(stk, z, idx)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        type(rpn_t), intent(in) :: z
        integer, optional, intent(in) :: idx
        if (present(idx)) then
            stk%sdata(idx) = z
        else
            stk%sdata(1) = z
        end if
    end subroutine set_stackt
    
    module function peek_stackt(stk, idx) result(r)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        integer, intent(in) :: idx 
        type(rpn_t) :: r
        if (idx >= 1 .and. idx <= stk%ssize) then
            r = stk%sdata(idx)
        else
            write(*,'(a,i0,a)') '***Invalid index (',idx,')'
            r = rpn_t()
        end if
    end function peek_stackt
    
    module function pop_stackt(stk) result(r)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        type(rpn_t) :: r
        integer :: i
        r = stk%sdata(1)
        do i=1,stk%ssize-1
            stk%sdata(i) = stk%sdata(i+1)
        end do
        stk%sdata(stk%ssize) = rpn_t()
        if (stk%high_water > 0) &
            stk%high_water = stk%high_water - 1
    end function pop_stackt
    
    module subroutine clear_stackt(stk)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        integer :: i
        do i=1,stk%ssize
            stk%sdata(i) = rpn_t()
        end do
        stk%high_water = 0
    end subroutine clear_stackt
    
    module subroutine swap_stackt(stk)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        type(rpn_t) :: z
        if (stk%high_water < 2) return
        z = stk%sdata(1)
        stk%sdata(1) = stk%sdata(2)
        stk%sdata(2) = z
    end subroutine swap_stackt
    
    module subroutine rotate_up_stackt(stk)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        type(rpn_t) :: z
        if (stk%high_water < 2) return
        z = stk%pop()
        stk%high_water = stk%high_water + 1
        call stk%set(z,stk%high_water)
    end subroutine rotate_up_stackt
    
    module subroutine rotate_down_stackt(stk)
        class(STACK_SIZE_TYPE), intent(inout) :: stk
        type(rpn_t) :: z
        if (stk%high_water < 2) return
        z = stk%peek(stk%high_water)
        stk%high_water = stk%high_water - 1
        call stk%push(z)
    end subroutine rotate_down_stackt

end submodule stack_sm

! Implementation code for rpn_t
submodule (rpn_stack) rpn_sm
    use iso_fortran_env, only: output_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_is_nan
    use hp_maths
    implicit none

    ! Opaque context for the Lambert-W Newton-Raphson callbacks: carries the
    ! operand u (and, for the second branch, the first solution s) so the
    ! callbacks can be module procedures instead of internal closures. flang
    ! then emits no stack trampoline (Android forbids an executable stack).
    type :: w_ctx_t
        real(8) :: u
        real(8) :: s = 0.0d0
    end type w_ctx_t

contains

    ! A value as value_string gives it; dt(1) asks for every part in full
    module subroutine write_rpns(se, unit, iotype, v_list, iostat, iomsg)
        class(rpn_t), intent(in)    :: se
        integer, intent(in)         :: unit
        character(*), intent(in)    :: iotype
        integer, intent(in)         :: v_list(:)
        integer, intent(out)        :: iostat
        character(*), intent(inout) :: iomsg
        logical :: full
        integer :: i, j
        iostat = 0
        full = size(v_list) > 0
        if (.not. allocated(se%mat)) then
            write(unit,'(a)', iostat=iostat, iomsg=iomsg) value_string(se%zdata, se%is_cartesian(), full)
            return
        end if
        ! On one line, as it would be typed: [ [1 2] [3 4] ]. Child
        ! output does not end the record, so it is written in pieces.
        write(unit,'(a)', iostat=iostat, iomsg=iomsg) '['
        do i = 1, size(se%mat, 1)
            do j = 1, size(se%mat, 2)
                if (j == 1) write(unit,'(a)', iostat=iostat, iomsg=iomsg) ' ['
                if (j > 1) write(unit,'(a)', iostat=iostat, iomsg=iomsg) ' '
                write(unit,'(a)', iostat=iostat, iomsg=iomsg) value_string(se%mat(i,j), .true., full)
            end do
            write(unit,'(a)', iostat=iostat, iomsg=iomsg) ']'
        end do
        write(unit,'(a)', iostat=iostat, iomsg=iomsg) ' ]'
    end subroutine write_rpns
    
    ! Convert real to string inserting a leading 0 if necessary.
    ! Every displayed value passes through here, so a signed zero is
    ! normalised once: -0.0 shows as 0 whatever the compiler produced.
    ! The value is rounded here on its 15 decimal digits, ties away from
    ! zero, so the runtime is handed a value that needs no rounding and
    ! every compiler shows the same: 1.005 at fix2 is 1.01.
    module subroutine to_string(x, str)
        real(8), intent(in) :: x
        character(len=:), allocatable, intent(out) :: str
        character(len=32) :: s
        character(1) :: mark
        real(8) :: v
        mark = decimal_mark()
        v = r_decimal_clean(merge(0.0d0, x, x == 0))
        s = ' '
        ! Infinity and NaN as words: the runtime may write Inf or Infinity
        ! (processor dependent - flang 21 writes Inf in a narrow field)
        if (ieee_is_nan(v)) then
            s = 'NaN'
        else if (.not. ieee_is_finite(v)) then
            s = merge('-Infinity', ' Infinity', v < 0)
        ! A whole number as one, while it is short of engineering form
        else if (int_display .and. abs(v) < 1.0d7 .and. &
                 abs(v - anint(v)) <= eps*abs(v)) then
            write(s,fmt='(i0)') nint(v)
        ! Plain while the decimal places can show a significant digit;
        ! fix0 rounds everything below 1e7 to a whole number
        else if (v == 0 .or. (abs(v) < 1.0d7 .and. &
                (dec_places == 0 .or. abs(v) >= 10.0d0**(-dec_places)))) then
            v = r_decimal_round(v, dec_places)
            if (dec_places == 0) then
                write(s,fmt='(i0)') nint(v)
            else
                write(s(2:),fmt='('//f_small//')',decimal=decimal) v
            end if
        else
            ! Engineering form shows one to three digits before the mark
            v = r_decimal_sig(v, modulo(r_decimal_exponent(v), 3) + 1 + dec_places)
            write(s(2:),fmt='('//f_large//')',decimal=decimal) v
            ! The default exponent field drops the E once |exponent| > 99
            if (index(s,'E') == 0) then
                write(s(2:),fmt='('//f_large3//')',decimal=decimal) v
            end if
            ! en<w>.0 still writes the decimal mark: 100.E+18 -> 100E+18
            if (dec_places == 0) then
                associate (i => index(s, mark//'E'))
                    if (i > 0) s = s(:i-1)//s(i+1:)
                end associate
            end if
        end if
        ! f0.d drops the leading zero
        if (s(2:3) == '-'//mark) then
            s(1:3) = '-0'//mark
        else if (s(2:2) == mark) then
            s(1:2) = '0'//mark
        end if
        str = trim(adjustl(s))
    end subroutine to_string

    module function is_integer_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        real(8) :: x
        x = this%zdata%re
        r = (abs(nint(x)-x) < eps .and. abs(this%zdata%im) < eps)
    end function is_integer_rpns

    module function is_cartesian_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = this%is_cart
    end function is_cartesian_rpns

    module function is_real_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = this%zdata%im == 0 .and. .not. allocated(this%mat)
    end function is_real_rpns

    pure module function is_matrix_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = allocated(this%mat)
    end function is_matrix_rpns

    pure module subroutine set_matrix_rpns(this, a)
        class(rpn_t), intent(inout) :: this
        complex(real64), intent(in) :: a(:,:)
        this%zdata   = 0
        this%is_cart = .true.
        this%mat     = a
    end subroutine set_matrix_rpns

    pure module function get_matrix_rpns(this) result(a)
        class(rpn_t), intent(in) :: this
        complex(real64), allocatable :: a(:,:)
        if (allocated(this%mat)) then
            a = this%mat
        else
            allocate(a(0,0))
        end if
    end function get_matrix_rpns

    pure module function rows_rpns(this) result(n)
        class(rpn_t), intent(in) :: this
        integer :: n
        n = 0
        if (allocated(this%mat)) n = size(this%mat, 1)
    end function rows_rpns

    pure module function cols_rpns(this) result(n)
        class(rpn_t), intent(in) :: this
        integer :: n
        n = 0
        if (allocated(this%mat)) n = size(this%mat, 2)
    end function cols_rpns

    module function is_positive_real_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = this%zdata%im == 0 .and. this%zdata%re > 0 .and. .not. allocated(this%mat)
    end function is_positive_real_rpns

    module function is_nonnegative_real_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = this%zdata%im == 0 .and. this%zdata%re >= 0 .and. .not. allocated(this%mat)
    end function is_nonnegative_real_rpns

    module subroutine set_angle_unit_rpns(this, degrees)
        class(rpn_t), intent(inout) :: this
        logical, intent(in) :: degrees
        if (.not. this%is_cart) then
            this%zdata%im = this%zdata%im*merge(to_deg, to_rad, degrees)
        end if
    end subroutine set_angle_unit_rpns

    module function get_value_rpns(this, is_cartesian) result(r)
        class(rpn_t), intent(in)       :: this
        logical, optional, intent(out) :: is_cartesian
        complex(8) :: r
        r = this%zdata
        if (present(is_cartesian)) then
            is_cartesian = this%is_cart
        end if
    end function get_value_rpns

    module subroutine set_value_rpns(this, z, is_cartesian)
        class(rpn_t), intent(inout)      :: this
        complex(8), optional, intent(in) :: z
        logical, optional, intent(in)    :: is_cartesian
        if (present(z)) then
            this%zdata = z
        end if
        if (present(is_cartesian)) then
            this%is_cart = is_cartesian
        end if
    end subroutine set_value_rpns

    module subroutine set_to_rpns(this, z)
        class(rpn_t), intent(inout) :: this
        type(rpn_t), intent(in) :: z
        this%zdata = z%zdata
        this%is_cart = z%is_cart
        if (allocated(z%mat)) then
            this%mat = z%mat
        else if (allocated(this%mat)) then
            deallocate(this%mat)
        end if
    end subroutine set_to_rpns

    module function add_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        type(rpn_t) :: s
        logical :: is_cart
        is_cart = a%is_cartesian() ! The output will be set to this
        if (a%is_cartesian()) then
            r = a
        else
            r = to_cartesian(a)
        end if
        if (b%is_cartesian()) then
            r%zdata = r%zdata + b%zdata
        else
            s = to_cartesian(b)
            r%zdata = r%zdata + s%zdata
        end if
        if (.not. is_cart) then
            r = to_polar(r)
        end if
    end function add_rpns
    
    module function subtract_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        type(rpn_t) :: s
        logical :: is_cart
        is_cart = a%is_cartesian() ! The output will be set to this
        if (a%is_cartesian()) then
            r = a
        else
            r = to_cartesian(a)
        end if
        if (b%is_cartesian()) then
            r%zdata = r%zdata - b%zdata
        else
            s = to_cartesian(b)
            r%zdata = r%zdata - s%zdata
        end if
        if (.not. is_cart) then
            r = to_polar(r)
        end if
    end function subtract_rpns
    
    module function multiply_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        type(rpn_t) :: s
        logical :: is_cart
        is_cart = a%is_cartesian() ! The output will be set to this
        if (a%is_cartesian()) then
            r = a
        else
            r = to_cartesian(a)
        end if
        if (b%is_cartesian()) then
            r%zdata = r%zdata * b%zdata
        else
            s = to_cartesian(b)
            r%zdata = r%zdata * s%zdata
        end if
        if (.not. is_cart) then
            r = to_polar(r)
        end if
    end function multiply_rpns
    
    module function divide_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        type(rpn_t) :: s
        logical :: is_cart
        is_cart = a%is_cartesian() ! The output will be set to this
        if (a%is_cartesian()) then
            r = a
        else
            r = to_cartesian(a)
        end if
        if (b%is_cartesian()) then
            r%zdata = r%zdata / b%zdata
        else
            s = to_cartesian(b)
            r%zdata = r%zdata / s%zdata
        end if
        if (.not. is_cart) then
            r = to_polar(r)
        end if
    end function divide_rpns
    
    module function power_rpns(this, x) result(r)
        class(rpn_t), intent(in) :: this
        real(8), intent(in) :: x
        type(rpn_t) :: r
        type(rpn_t) :: z
        logical     :: is_cart
        is_cart = this%is_cartesian()
        if (.not. is_cart) then
            z = to_cartesian(this)
        else
            z = this
        end if
        r%zdata = c_pow(z%zdata, x)
        if (.not. is_cart) then
            r = to_polar(r)
        end if
    end function power_rpns
    
    module function to_cartesian_rpns(stk_z) result(r)
        type(rpn_t), intent(in) :: stk_z
        type(rpn_t) :: r
        real(8) :: s
        real(8) :: theta
        if (.not. stk_z%is_cartesian()) then
            s = stk_z%zdata%re
            theta = stk_z%zdata%im * merge(to_rad,1.0d0,degrees_mode)
            r%zdata%re = round(s * cos(theta))
            r%zdata%im = round(s * sin(theta))
            r%is_cart = .true.
        else
            r = stk_z
        end if
    end function to_cartesian_rpns

        
    module function to_polar_rpns(stk_z) result(r)
        type(rpn_t), intent(in) :: stk_z
        type(rpn_t) :: r
        if (stk_z%is_cartesian()) then
            call r%set_value(to_polar_internal(stk_z%get_value()),is_cartesian = .false.)
        else
            r = stk_z
        end if
    contains
        complex(8) function to_polar_internal(z)
            complex(8), intent(in) :: z
            real(8) :: r
            real(8) :: theta
            r = sqrt(real(z * conjg(z),8))
            theta = atan2(aimag(z), real(z))
            to_polar_internal%re = r
            to_polar_internal%im = theta * merge(1/to_rad,1.0d0,degrees_mode)
        end function to_polar_internal
    end function to_polar_rpns
    
    module function add_fr(a,b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r = a + b
    end function add_fr

    module function hypot_fr(a,b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        ! of complex values, the length of the pair: their moduli
        call r%set_value(cmplx(r_hypot(abs(a%zdata), abs(b%zdata)), 0, 8))
    end function hypot_fr

    module function subtract_fr(a,b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r = a - b
    end function subtract_fr
    
    module function multiply_fr(a,b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r = a * b
    end function multiply_fr
    
    module function divide_fr(a,b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r = a / b
    end function divide_fr
    
    module function percent_fr(a,b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r = a * b / rpn_t(cmplx(100.0d0,0.0d0,8))
    end function percent_fr

    module function power_fr(a, b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r = a ** real(b%zdata)
    end function power_fr
    
    module function power_2_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = a ** 2.0d0
    end function power_2_fr

    module function power_3_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = a ** 3.0d0
    end function power_3_fr

    module function sqrt_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        call r%set_value(c_sqrt(a%zdata))
    end function sqrt_fr

    module function cbrt_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        ! A real operand has a real cube root; the principal complex branch
        ! would turn -8 into (1,1.732) instead of -2
        if (a%is_real()) then
            call r%set_value(cmplx(r_cbrt(a%zdata%re),0,8))
        else
            call r%set_value(c_cbrt(a%zdata))
        end if
    end function cbrt_fr

    module function reciprocal_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(1.0d0)/a
    end function reciprocal_fr

    module function conj_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = a
        call r%set_value(c_conj(a%zdata))
    end function conj_fr
    
    module function len_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        type(rpn_t) :: s
        s = a * conj_fr(a)
        r = rpn_t(cmplx(sqrt(real(s%zdata%re,8)),0.0d0,8))
    end function len_fr
    
    module function swap_real_imaginary_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = a
        call r%set_value(c_swap_reim(a%zdata))
    end function swap_real_imaginary_fr
    
    module function chs_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_negate(a%zdata))
    end function chs_fr
    
    ! Factor taking a circular-trig argument from the user's angle unit to
    ! radians. Complex mode always works in radians, as on the HP-15C.
    pure function trig_to_rad() result(s)
        real(8) :: s
        s = merge(to_rad, 1.0d0, degrees_mode .and. .not. complex_mode)
    end function trig_to_rad

    module function sine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_sin(a%zdata * trig_to_rad()))
    end function sine_fr

    module function cosine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_cos(a%zdata * trig_to_rad()))
    end function cosine_fr

    module function tangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_tan(a%zdata * trig_to_rad()))
    end function tangent_fr

    module function hsine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_sinh(a%zdata))
    end function hsine_fr

    module function hcosine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_cosh(a%zdata))
    end function hcosine_fr

    module function htangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_tanh(a%zdata))
    end function htangent_fr

    module function asine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_asin(a%zdata) / trig_to_rad())
    end function asine_fr

    module function acosine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_acos(a%zdata) / trig_to_rad())
    end function acosine_fr

    module function atangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_atan(a%zdata) / trig_to_rad())
    end function atangent_fr

    module function ahsine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_asinh(a%zdata))
    end function ahsine_fr

    module function ahcosine_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_acosh(a%zdata))
    end function ahcosine_fr

    module function ahtangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_atanh(a%zdata))
    end function ahtangent_fr

    module function secant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_sec(a%zdata * trig_to_rad()))
    end function secant_fr

    module function cosecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_csc(a%zdata * trig_to_rad()))
    end function cosecant_fr

    module function cotangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_cot(a%zdata * trig_to_rad()))
    end function cotangent_fr

    module function hsecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_sech(a%zdata))
    end function hsecant_fr

    module function hcosecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_csch(a%zdata))
    end function hcosecant_fr

    module function hcotangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_coth(a%zdata))
    end function hcotangent_fr

    module function asecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_asec(a%zdata) / trig_to_rad())
    end function asecant_fr

    module function acosecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_acsc(a%zdata) / trig_to_rad())
    end function acosecant_fr

    module function acotangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_acot(a%zdata) / trig_to_rad())
    end function acotangent_fr

    module function ahsecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_asech(a%zdata))
    end function ahsecant_fr

    module function ahcosecant_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_acsch(a%zdata))
    end function ahcosecant_fr

    module function ahcotangent_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_acoth(a%zdata))
    end function ahcotangent_fr
 
    module function exp_2_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_exp2(a%zdata))
    end function exp_2_fr

    module function exp_e_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_exp(a%zdata))
    end function exp_e_fr

    module function exp_10_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_exp10(a%zdata))
    end function exp_10_fr

    module function ln_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_ln(a%zdata))
    end function ln_fr

    module function log2_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_log2(a%zdata))
    end function log2_fr

    module function lg_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(c_log10(a%zdata))
    end function lg_fr

    module function gamma_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        if (a%zdata%im == 0) then
            r = rpn_t(r_gamma(a%zdata%re))
        else
            r = rpn_t(c_gamma(a%zdata))
        end if
    end function gamma_fr

    module function w_fr(a) result(res)
        type(rpn_t), intent(in) :: a
        !type(rpn_t) :: r
        real(8), allocatable :: res(:)
        ! Invoke NR to calculate Lambert-W
        res = W(a%zdata%re)
    end function w_fr

    module function W(u) result(res)
        real(8), intent(in) :: u
        real(8), allocatable :: res(:)
        procedure(value_fun_g), pointer :: wf
        procedure(value_fun_g), pointer :: wf2
        type(res_info_t)    :: r
        real(8), parameter  :: e = exp(1.0d0)
        real(8) :: x0, xc
        integer :: n_solutions
        real(8) :: solns(2)
        type(w_ctx_t) :: wc

        n_solutions = 1
        wc%u = u
        if (u < 0) then
            ! f(x) = e^x + x/u
            ! So in this case we're intersection the line y = x/|u| with the exponential curve y = e^x
            !
            ! The closest point on the line to the curve occurs at xc = ln(-ln|u|) - ln(|u|)
            !
            ! So:
            !     e^xc > xc/|u|  => 0 solutions
            !     e^xc = xc/|u|  => 1 solutions
            !     e^xc < xc/|u|  => 2 solutions
            !
            wf2 => W_minus2
            if (u > -1.0d0/exp(1.0d0)) then
                xc = log(-log(-u)) - log(-u)
                if (exp(xc) > -xc/u) then
                    n_solutions = 0
                else if (exp(xc) == -xc/u) then
                    n_solutions = 1
                else
                    n_solutions = 2
                end if
                x0 = xc
            else
                x0 = 0.0d0
            end if
            
        else
            wf2 => W_plus2
            x0 = 0.0d0
        end if
        if (n_solutions == 0) then
            write(*,'(a)') '****Error: no solution'
            res = [0.0d0]
            return
        end if
       
        !write(*,'(a,i3)') 'n_solutions = ',n_solutions
        
!         module subroutine modified_newton_raphson_ncl(f, rdf, x0, eps, ilimit, res)
!             procedure(value_fun_g)           :: f
!             procedure(rvalue_fun), pointer  :: rdf
!             real(8), intent(in)             :: x0
!             real(8), intent(in)             :: eps
!             integer, intent(in), optional   :: ilimit
!             type(res_info_t), intent(out)   :: res
!         end subroutine modified_newton_raphson_ncl

        call modified_newton_raphson(wf2, x0, 1.0d-10, r, 32, ctx=wc)
        if (.not. r%solved) then
            write(*,'(a)') '****Error: no solution'
            res = [0.0d0]
            return
        end if
        if (u > 0) then
            solns(1) = exp(r%solution)
        else
            solns(1) = -r%solution
        end if
        if (n_solutions == 2) then
            wf2 => W_minus2_s
            wc%s = r%solution
            !write(*,'(a,f0.8,3x,2(a,f0.8))') 'u = ',u,'; x0 = ',x0,';  s = ',s
            call modified_newton_raphson(wf2, x0, 1.0d-10, r, 32, ctx=wc)
            if (.not. r%solved) then
                write(*,'(a)') '****Error: no solution'
                res = 0.0d0
                return
            end if
            solns(2) = -r%solution
        end if
        if (n_solutions == 1) then
            res = [solns(1)]
        else
            res = solns
        end if
        !write(*,*) solns(1:n_solutions)
        return

    end function W

    ! Lambert-W residual functions, one per branch. Module procedures (not
    ! internal closures of W) so their address can be taken without a flang
    ! trampoline; the operand u and first-branch solution s arrive via ctx.
    function W_plus2(x, ctx, err) result(res)
        class(T1), intent(in)          :: x
        class(*), intent(in), optional :: ctx
        integer, optional, intent(out) :: err
        class(T1), allocatable         :: res
        if (present(err)) err = 0
        select type (ctx)
        type is (w_ctx_t)
            associate (u => ctx%u)
                allocate(res, source = (exp(x) + x - log(u)))
            end associate
        end select
    end function W_plus2

    function W_minus2(x, ctx, err) result(res)
        class(T1), intent(in)          :: x
        class(*), intent(in), optional :: ctx
        integer, optional, intent(out) :: err
        class(T1), allocatable         :: res
        if (present(err)) err = 0
        select type (ctx)
        type is (w_ctx_t)
            associate (u => ctx%u)
                allocate(res, source = exp(x) + x/u)
            end associate
        end select
    end function W_minus2

    function W_minus2_s(x, ctx, err) result(res)
        class(T1), intent(in)          :: x
        class(*), intent(in), optional :: ctx
        integer, optional, intent(out) :: err
        class(T1), allocatable         :: res
        if (present(err)) err = 0
        select type (ctx)
        type is (w_ctx_t)
            associate (u => ctx%u, s => ctx%s)
                allocate(res, source = (exp(x) + x/u)/(x-s))
            end associate
        end select
    end function W_minus2_s
        
    module function fact_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        r = rpn_t(r_factorial(a%zdata%re))
    end function fact_fr

    module function ncr_fr(a, b) result(r)
        type(rpn_t), intent(in) :: a, b
        type(rpn_t) :: r
        r = rpn_t(r_ncr(a%zdata%re, b%zdata%re))
    end function ncr_fr

    module function npr_fr(a, b) result(r)
        type(rpn_t), intent(in) :: a, b
        type(rpn_t) :: r
        r = rpn_t(r_npr(a%zdata%re, b%zdata%re))
    end function npr_fr

    module function root_fr(a, b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        real(8)     :: bc
        integer     :: i
        type(rpn_t) :: base
        complex(8)  :: z
        logical     :: a_is_cart
        real(8)     :: s, delta_theta, theta0, phi
        real(8), parameter :: two_pi = 8*atan(1.0d0)
       
        bc = real(b%get_value())
        r = power_fr(a, rpn_t(1.0d0/bc))
        ! If b is an integer >= 2 calculate all roots
        if (b%is_integer() .and. bc >= 2) then
            nroots = nint(bc)
            if (allocated(roots)) then
                deallocate(roots)
            end if
            a_is_cart = a%is_cartesian()
            base = to_polar_rpns(a)
            z = base%get_value()
            s = z%re ** (1.0d0/bc)
            theta0 = merge(z%im*to_rad,z%im,degrees_mode)/nroots
            delta_theta = two_pi/nroots
            allocate(roots(nroots))
            do i=1, nroots
                phi = theta0 + (i-1)*delta_theta
                if (a_is_cart) then
                    roots(i) = rpn_t(cmplx(round(s*cos(phi)),round(s*sin(phi)),8),a_is_cart)
                else
                    if (degrees_mode) phi = phi*to_deg
                    roots(i) = rpn_t(cmplx(s,round(phi),8),a_is_cart)
                end if
            end do
            r = roots(1)
            current_root = 1
            ! Real mode: a negative real has a real odd root (as cbrt), which
            ! is root (n+1)/2 of the table; the principal one is complex
            if (.not. complex_mode .and. a%is_real() .and. a%zdata%re < 0 &
                .and. mod(nroots, 2) == 1) then
                current_root = (nroots + 1)/2
                roots(current_root) = rpn_t(cmplx(r_root(a%zdata%re, bc), 0, 8))
                r = roots(current_root)
            end if
        else
            r = a ** (1.0d0/bc)
        end if
        
    end function root_fr

    module function next_root_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        if (nroots > 0) then
            if (current_root == nroots) then
                current_root = 1
            else
                current_root = current_root + 1
            end if
            r = roots(current_root)
        else
            r = a
        end if
    end function next_root_fr

    module function previous_root_fr(a) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        if (nroots > 0) then
            if (current_root == 1) then
                current_root = nroots
            else
                current_root = current_root - 1
            end if
            r = roots(current_root)
        else
            r = a
        end if
    end function previous_root_fr

    module function atangent2_fr(a, b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        r%zdata = r_atan2(real(a%zdata,8),real(b%zdata,8)) * merge(to_deg,1.0d0,degrees_mode)
    end function atangent2_fr
    
    module function round(x) result(r)
        real(8), intent(in) :: x
        real(8) :: r
        if (abs(x) < eps) then
            r = 0
        else
            r = x
        end if
    end function round
        
    module subroutine init()
        call set_places(dec_places)
    end subroutine init

    module subroutine set_decimal_comma(on)
        logical, intent(in) :: on
        decimal = merge('COMMA', 'POINT', on)
    end subroutine set_decimal_comma

    module function decimal_mode() result(r)
        character(5) :: r
        r = decimal
    end function decimal_mode

    module function decimal_mark() result(r)
        character(1) :: r
        r = merge(',', '.', decimal == 'COMMA')
    end function decimal_mark

    module function value_separator() result(r)
        character(1) :: r
        r = merge(';', ',', decimal == 'COMMA')
    end function value_separator

    module subroutine set_places(n)
        integer, intent(in) :: n
        write(f_small,'(2(a,i0),a)')  'f',0,'.',n
        write(f_large,'(2(a,i0),a)') 'en',10+n,'.',n
        write(f_large3,'(2(a,i0),a)') 'en',11+n,'.',n,'e3'
        dec_places = n
    end subroutine set_places
    
    module function get_places() result(r)
        integer :: r
        r = dec_places
    end function get_places

    module subroutine set_int_display(on)
        logical, intent(in) :: on
        int_display = on
    end subroutine set_int_display

    module function get_int_display() result(r)
        logical :: r
        r = int_display
    end function get_int_display

    ! A part that would not change the other if added to it, or that is
    ! rounding noise beside 1 (what is left of e^(i pi) + 1)
    pure function negligible(part, other) result(r)
        real(8), intent(in) :: part, other
        logical :: r
        r = abs(part) <= eps*max(abs(other), 1.0d0)
    end function negligible

    module function value_string(z, is_cart, full) result(str)
        complex(8), intent(in) :: z
        logical, intent(in)    :: is_cart, full
        character(len=:), allocatable :: str
        character(*), parameter :: ANGLE = '∠'
        character(len=:), allocatable :: s_re, s_im
        logical :: show_re, show_im
        call to_string(z%re, s_re)
        call to_string(z%im, s_im)
        if (.not. is_cart) then
            str = s_re//ANGLE//s_im
            return
        end if
        if (full) then
            show_im = z%im /= 0
            show_re = z%re /= 0
        else
            show_im = .not. negligible(z%im, z%re)
            show_re = .not. negligible(z%re, z%im)
        end if
        if (.not. show_im) then
            str = s_re
            return
        end if
        ! A coefficient that is 1, or is shown as the whole number 1, is not
        ! written: i, -i, 1+i
        if (z%im == 1 .or. s_im == '1') then
            s_im = 'i'
        else if (z%im == -1 .or. s_im == '-1') then
            s_im = '-i'
        else
            s_im = s_im//'i'
        end if
        if (.not. show_re) then
            str = s_im
        else if (s_im(1:1) == '-') then
            str = s_re//s_im
        else
            str = s_re//'+'//s_im
        end if
    end function value_string
    
end submodule rpn_sm
