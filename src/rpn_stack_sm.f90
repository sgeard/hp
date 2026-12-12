! Implementation code for stack
submodule (rpn_stack) stack_sm
    use iso_fortran_env, only: output_unit
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none

contains

    module subroutine set_legend_stackt(stk, legend)
        class(stack_t), intent(inout) :: stk
        character(len=2), intent(in)     :: legend(:)
        stk%legend = legend
    end subroutine set_legend_stackt

    pure module function get_size_stackt(stk) result(r)
        class(stack_t), intent(in) :: stk
        integer :: r
        r = stk%high_water
    end function get_size_stackt

    pure module function same_stackt(stk, other) result(r)
        class(stack_t), intent(in) :: stk, other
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
    pure module function finite_stackt(stk) result(r)
        class(stack_t), intent(in) :: stk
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
        class(stack_t), intent(in) :: stk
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
        class(stack_t), intent(inout) :: stk
        type(rpn_t), intent(in) :: z
        integer :: i
        do i=stk%ssize,2,-1
            stk%sdata(i) = stk%sdata(i-1)
        end do
        stk%sdata(1) = z
        if (stk%high_water < stk%ssize) &
            stk%high_water = stk%high_water + 1
    end subroutine push_stackt
    
    module subroutine push_r_stackt(stk, x)
        class(stack_t), intent(inout) :: stk
        real(8), intent(in) :: x
        type(rpn_t) :: z
        z = rpn_t(cmplx(x,0.0d0,8))
        call stk%push_stackt(z)
    end subroutine push_r_stackt
    
    module subroutine push_all_stackt(stk, z, is_cart)
        class(stack_t), intent(inout) :: stk
        complex(8), intent(in) :: z
        logical, intent(in), optional :: is_cart
        if (present(is_cart)) then
            call stk%push_stackt(rpn_t(z,is_cart))
        else
            call stk%push_stackt(rpn_t(z))
        end if
    end subroutine push_all_stackt

    module subroutine set_stackt(stk, z, idx)
        class(stack_t), intent(inout) :: stk
        type(rpn_t), intent(in) :: z
        integer, optional, intent(in) :: idx
        if (present(idx)) then
            stk%sdata(idx) = z
        else
            stk%sdata(1) = z
        end if
    end subroutine set_stackt
    
    module function peek_stackt(stk, idx) result(r)
        class(stack_t), intent(in) :: stk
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
        class(stack_t), intent(inout) :: stk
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
        class(stack_t), intent(inout) :: stk
        integer :: i
        do i=1,stk%ssize
            stk%sdata(i) = rpn_t()
        end do
        stk%high_water = 0
    end subroutine clear_stackt
    
    module subroutine swap_stackt(stk)
        class(stack_t), intent(inout) :: stk
        type(rpn_t) :: z
        if (stk%high_water < 2) return
        z = stk%sdata(1)
        stk%sdata(1) = stk%sdata(2)
        stk%sdata(2) = z
    end subroutine swap_stackt
    
    module subroutine rotate_up_stackt(stk)
        class(stack_t), intent(inout) :: stk
        type(rpn_t) :: z
        if (stk%high_water < 2) return
        z = stk%pop()
        stk%high_water = stk%high_water + 1
        call stk%set(z,stk%high_water)
    end subroutine rotate_up_stackt
    
    module subroutine rotate_down_stackt(stk)
        class(stack_t), intent(inout) :: stk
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

    ! ---- the functions of one number: a table of them ---------------------
    ! A kernel is a pure function of a complex value, in hp_maths or (the
    ! few with a real case of their own) at the end of this submodule.
    abstract interface
        pure function kernel_f(z) result(w)
            import :: real64
            complex(real64), intent(in) :: z
            complex(real64)             :: w
        end function kernel_f
    end interface

    integer, parameter :: ANGLE_NONE = 0   ! neither takes nor gives an angle
    integer, parameter :: ANGLE_IN   = 1   ! of an angle (sin)
    integer, parameter :: ANGLE_OUT  = 2   ! gives an angle (asin)
    integer, parameter :: CALC = 9         ! in `exact`: no exact value, work it out

    type op_t
        character(8) :: names(3) = ''
        procedure(kernel_f), pointer, nopass :: f => null()
        integer :: angle = ANGLE_NONE
        integer :: mat   = MAT_NONE
        ! a circular function at 0, 1, 2 and 3 quarter turns, where that is
        ! exactly 0, 1 or -1
        integer :: exact(0:3) = CALC
        ! not a kernel: a step (+1, -1) round the roots last taken
        integer :: root_step = 0
    end type op_t

    type(op_t) :: ops(64)
    integer    :: nops = 0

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

    pure module function is_integer_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        real(8) :: x
        x = this%zdata%re
        r = (abs(anint(x)-x) < eps .and. abs(this%zdata%im) < eps)
    end function is_integer_rpns

    pure module function is_cartesian_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = this%is_cart
    end function is_cartesian_rpns

    pure module function is_real_rpns(this) result(r)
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

    pure module function is_nonnegative_real_rpns(this) result(r)
        class(rpn_t), intent(in) :: this
        logical :: r
        r = this%zdata%im == 0 .and. this%zdata%re >= 0 .and. .not. allocated(this%mat)
    end function is_nonnegative_real_rpns

    module function get_value_rpns(this, is_cartesian) result(r)
        class(rpn_t), intent(in)       :: this
        logical, optional, intent(out) :: is_cartesian
        complex(8) :: r
        r = this%zdata
        if (present(is_cartesian)) then
            is_cartesian = this%is_cart
        end if
    end function get_value_rpns

    pure module subroutine set_value_rpns(this, z, is_cartesian)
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

    ! a and b combined by `op` (+ - * /). Both are worked on in cartesian
    ! form, and the result is given the form of a.
    function combined(a, b, op) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        character(1), intent(in) :: op
        type(rpn_t) :: r
        type(rpn_t) :: s
        r = to_cartesian(a)
        s = to_cartesian(b)
        select case (op)
        case ('+')
            r%zdata = r%zdata + s%zdata
        case ('-')
            r%zdata = r%zdata - s%zdata
        case ('*')
            r%zdata = r%zdata * s%zdata
        case ('/')
            r%zdata = r%zdata / s%zdata
        end select
        if (.not. a%is_cartesian()) r = to_polar(r)
    end function combined

    module function add_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        r = combined(a, b, '+')
    end function add_rpns

    module function subtract_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        r = combined(a, b, '-')
    end function subtract_rpns

    module function multiply_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        r = combined(a, b, '*')
    end function multiply_rpns

    module function divide_rpns(a, b) result(r)
        class(rpn_t), intent(in) :: a
        type(rpn_t), intent(in)  :: b
        type(rpn_t) :: r
        r = combined(a, b, '/')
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
            r%zdata%re = s * round(cos(theta))
            r%zdata%im = s * round(sin(theta))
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
            r = abs(z)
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
        ! Divided first: 1e308 10 % is 1e307, though 1e308 * 10 overflows
        r = a * (b / rpn_t(cmplx(100.0d0,0.0d0,8)))
    end function percent_fr

    ! y**x. A real exponent goes by power_rpns (a whole one multiplies);
    ! an exponent with an imaginary part by the complex power. The operands
    ! are cartesian (invoke_binary sees to it).
    module function power_fr(a, b) result(r)
        type(rpn_t), intent(in) :: a
        type(rpn_t), intent(in) :: b
        type(rpn_t) :: r
        if (b%zdata%im == 0) then
            r = a ** real(b%zdata)
        else
            r = rpn_t(c_pow_c(a%zdata, b%zdata))
        end if
    end function power_fr
    
    ! Factor taking a circular-trig argument from the user's angle unit to
    ! radians. Complex mode always works in radians, as on the HP-15C.
    pure function trig_to_rad() result(s)
        real(8) :: s
        s = merge(to_rad, 1.0d0, degrees_mode .and. .not. complex_mode)
    end function trig_to_rad

    ! The argument of a circular function, in radians. A real angle in
    ! degrees is first reduced to less than a turn, which is exact, and if
    ! it is then a whole number of quarter turns `quarter` says how many
    ! (0 to 3): the function is there exactly 0, 1 or -1, which the
    ! conversion to radians cannot give (90 cos was 6.1E-17). Otherwise
    ! quarter is -1.
    pure subroutine trig_argument(a, z, quarter)
        type(rpn_t), intent(in) :: a
        complex(8), intent(out) :: z
        integer, intent(out)    :: quarter
        real(8) :: r

        quarter = -1
        if (degrees_mode .and. .not. complex_mode .and. a%zdata%im == 0 &
            .and. ieee_is_finite(a%zdata%re)) then
            r = mod(a%zdata%re, 360.0d0)
            if (mod(r, 90.0d0) == 0) quarter = modulo(nint(r/90), 4)
            z = cmplx(r*to_rad, 0, 8)
        else
            z = a%zdata * trig_to_rad()
        end if
    end subroutine trig_argument

    ! One row of the table. The kernel is a module procedure, never an
    ! internal one: a pointer to that needs an executable stack.
    subroutine add_op(f, n1, n2, n3, angle, mat, exact)
        procedure(kernel_f) :: f
        character(*), intent(in) :: n1
        character(*), intent(in), optional :: n2, n3
        integer, intent(in), optional :: angle, mat, exact(:)
        nops = nops + 1
        associate (o => ops(nops))
            o%f => f
            o%names(1) = n1
            if (present(n2)) o%names(2) = n2
            if (present(n3)) o%names(3) = n3
            if (present(angle)) o%angle = angle
            if (present(mat)) o%mat = mat
            if (present(exact)) o%exact = exact
        end associate
    end subroutine add_op

    subroutine add_root_step(name, step)
        character(*), intent(in) :: name
        integer, intent(in)      :: step
        nops = nops + 1
        ops(nops)%names(1)  = name
        ops(nops)%root_step = step
    end subroutine add_root_step

    subroutine fill_table()
        call add_op(c_negate,    '--')
        call add_op(c_conj,      '_')
        call add_op(c_swap_reim, 'ri')
        call add_op(k_recip,     '1/')
        call add_op(k_abs,       'len')
        call add_op(k_gamma,     'gamma')
        call add_op(k_fact,      '!')
        call add_root_step('>',  1)
        call add_root_step('<', -1)

        call add_op(k_sq,    '^2',   'sq',             mat=MAT_SQUARE)
        call add_op(k_cb,    '^3',   'cb',             mat=MAT_CUBE)
        call add_op(c_sqrt,  '^/2',  'sqrt',   '√',    mat=MAT_SPECTRAL)
        call add_op(k_cbrt,  '^/3',  'cbrt',           mat=MAT_SPECTRAL)
        call add_op(c_exp,   'exp',                    mat=MAT_EXP)
        call add_op(c_exp2,  '^*2',  'alog2',          mat=MAT_EXP2)
        call add_op(c_exp10, '^*10', 'alog10', 'alog', mat=MAT_EXP10)
        call add_op(c_ln,    'ln',                     mat=MAT_LOG)
        call add_op(c_log2,  'log2',                   mat=MAT_LOG)
        call add_op(c_log10, 'log10', 'log',           mat=MAT_LOG)

        call add_op(c_sin, 'sin',          angle=ANGLE_IN, mat=MAT_SPECTRAL, exact=[0, 1, 0, -1])
        call add_op(c_cos, 'cos',          angle=ANGLE_IN, mat=MAT_SPECTRAL, exact=[1, 0, -1, 0])
        ! Where a function has no finite value (90 tan) it is worked out
        ! from the angle in radians and is very large: an expression such
        ! as the tangent of a sum must still go through it.
        call add_op(c_tan, 'tan',          angle=ANGLE_IN, mat=MAT_SPECTRAL, exact=[0, CALC, 0, CALC])
        call add_op(c_sec, 'sec',          angle=ANGLE_IN, mat=MAT_SPECTRAL, exact=[1, CALC, -1, CALC])
        call add_op(c_csc, 'csc', 'cosec', angle=ANGLE_IN, mat=MAT_SPECTRAL, exact=[CALC, 1, CALC, -1])
        call add_op(c_cot, 'cot',          angle=ANGLE_IN, mat=MAT_SPECTRAL, exact=[CALC, 0, CALC, 0])

        call add_op(c_asin, 'asin',           angle=ANGLE_OUT, mat=MAT_SPECTRAL)
        call add_op(c_acos, 'acos',           angle=ANGLE_OUT, mat=MAT_SPECTRAL)
        call add_op(c_atan, 'atan',           angle=ANGLE_OUT, mat=MAT_SPECTRAL)
        call add_op(c_asec, 'asec',           angle=ANGLE_OUT, mat=MAT_SPECTRAL)
        call add_op(c_acsc, 'acsc', 'acosec', angle=ANGLE_OUT, mat=MAT_SPECTRAL)
        call add_op(c_acot, 'acot',           angle=ANGLE_OUT, mat=MAT_SPECTRAL)

        call add_op(c_sinh, 'sinh',           mat=MAT_SPECTRAL)
        call add_op(c_cosh, 'cosh',           mat=MAT_SPECTRAL)
        call add_op(c_tanh, 'tanh',           mat=MAT_SPECTRAL)
        call add_op(c_sech, 'sech',           mat=MAT_SPECTRAL)
        call add_op(c_csch, 'csch', 'cosech', mat=MAT_SPECTRAL)
        call add_op(c_coth, 'coth',           mat=MAT_SPECTRAL)

        call add_op(c_asinh, 'asinh',            mat=MAT_SPECTRAL)
        call add_op(c_acosh, 'acosh',            mat=MAT_SPECTRAL)
        call add_op(c_atanh, 'atanh',            mat=MAT_SPECTRAL)
        call add_op(c_asech, 'asech',            mat=MAT_SPECTRAL)
        call add_op(c_acsch, 'acsch', 'acosech', mat=MAT_SPECTRAL)
        call add_op(c_acoth, 'acoth',            mat=MAT_SPECTRAL)
    end subroutine fill_table

    module function function_index(name) result(op)
        character(*), intent(in) :: name
        integer :: op
        integer :: i
        if (nops == 0) call fill_table()
        op = 0
        if (len_trim(name) == 0) return
        do i = 1, nops
            if (any(ops(i)%names == name)) then
                op = i
                return
            end if
        end do
    end function function_index

    module function function_of_matrix(op) result(kind)
        integer, intent(in) :: op
        integer :: kind
        kind = ops(op)%mat
    end function function_of_matrix

    module function apply_function(op, a) result(r)
        integer, intent(in)     :: op
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        complex(8)  :: z, w
        integer     :: q

        associate (o => ops(op))
            if (o%root_step /= 0) then
                r = stepped_root(o%root_step, a)
                return
            end if
            z = a%zdata
            if (o%angle == ANGLE_IN) then
                call trig_argument(a, z, q)
                if (q >= 0) then
                    if (o%exact(q) /= CALC) then
                        r = rpn_t(cmplx(o%exact(q), 0, 8))
                        return
                    end if
                end if
            end if
            w = o%f(z)
            if (o%angle == ANGLE_OUT) w = w / trig_to_rad()
            r = rpn_t(w)
        end associate
    end function apply_function

    ! The kernels that are not hp_maths's as they stand

    pure function k_sq(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = c_pow(z, 2.0d0)
    end function k_sq

    pure function k_cb(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = c_pow(z, 3.0d0)
    end function k_cb

    ! A real operand has a real cube root; the principal complex branch
    ! would turn -8 into (1,1.732) instead of -2
    pure function k_cbrt(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        if (z%im == 0) then
            w = cmplx(r_cbrt(z%re), 0, 8)
        else
            w = c_cbrt(z)
        end if
    end function k_cbrt

    pure function k_recip(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = (1.0d0, 0.0d0)/z
    end function k_recip

    ! abs, not sqrt(z*conjg(z)): the square overflows above 1e154
    pure function k_abs(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = cmplx(abs(z), 0, 8)
    end function k_abs

    pure function k_gamma(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        if (z%im == 0) then
            w = cmplx(r_gamma(z%re), 0, 8)
        else
            w = c_gamma(z)
        end if
    end function k_gamma

    pure function k_fact(z) result(w)
        complex(real64), intent(in) :: z
        complex(real64)             :: w
        w = cmplx(r_factorial(z%re), 0, 8)
    end function k_fact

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
        type(rpn_t) :: base
        complex(8)  :: z

        bc = real(b%get_value())
        ! If b is a whole number >= 2 there are that many roots. Only what
        ! gives them is kept (modulus, first angle, how many), and a root is
        ! worked out when it is asked for: a table of them would have a
        ! billion entries for 2 1e9 ^/x.
        if (b%is_integer() .and. bc >= 2 .and. bc <= huge(nroots)) then
            nroots = nint(bc)
            base = to_polar_rpns(a)
            z = base%get_value()
            root_s      = z%re ** (1.0d0/bc)
            root_theta0 = merge(z%im*to_rad,z%im,degrees_mode)/nroots
            real_root_at = 0
            current_root = 1
            ! Real mode: a negative real has a real odd root (as cbrt), which
            ! is root (n+1)/2; the principal one is complex
            if (.not. complex_mode .and. a%is_real() .and. a%zdata%re < 0 &
                .and. mod(nroots, 2) == 1) then
                current_root = nroots/2 + 1
                real_root_at = current_root
                real_root    = r_root(a%zdata%re, bc)
            end if
            r = nth_root(current_root)
        else
            r = a ** (1.0d0/bc)
        end if

    end function root_fr

    ! Root k of the last whole root taken, as a cartesian value
    function nth_root(k) result(r)
        integer, intent(in) :: k
        type(rpn_t) :: r
        real(8) :: phi
        real(8), parameter :: two_pi = 8*atan(1.0d0)
        if (k == real_root_at) then
            r = rpn_t(cmplx(real_root, 0, 8))
        else
            phi = root_theta0 + real(k - 1, 8)*(two_pi/nroots)
            r = rpn_t(cmplx(root_s*round(cos(phi)), root_s*round(sin(phi)), 8))
        end if
    end function nth_root

    ! The next (step 1) or the previous (-1) of the roots last taken, going
    ! round; a itself when no whole root has been taken
    function stepped_root(step, a) result(r)
        integer, intent(in)     :: step
        type(rpn_t), intent(in) :: a
        type(rpn_t) :: r
        if (nroots > 0) then
            current_root = modulo(current_root - 1 + step, nroots) + 1
            r = nth_root(current_root)
        else
            r = a
        end if
    end function stepped_root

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
