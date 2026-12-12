module rpn_stack
    use iso_fortran_env, only: real64

    implicit none

    ! The stack has a fixed size. It was once a type with a length parameter,
    ! chosen by a macro for the compilers that could build one (a module
    ! variable of such a type came out with 0-sized components on gfortran
    ! and flang); every build now runs this one form.
    integer, parameter :: STACK_SIZE = 5

    ! What a function of one number is of a square matrix (function_of_matrix):
    ! nothing, a product, the exponential series (of the matrix times 1, ln 2
    ! or ln 10), or V f(D) V^-1 from its eigenvalues, a logarithm needing
    ! them all to be other than zero
    integer, parameter :: MAT_NONE = 0, MAT_SQUARE = 1, MAT_CUBE = 2, MAT_EXP = 3, &
                          MAT_EXP2 = 4, MAT_EXP10 = 5, MAT_LOG = 6, MAT_SPECTRAL = 7

    ! Type for the data that's going on to the stack: one number, or (when
    ! mat is allocated) one matrix. A matrix has no polar form and zdata is
    ! then not used.
    type rpn_t
        complex(real64), private :: zdata   = 0
        logical, private         :: is_cart = .true.
        complex(real64), allocatable, private :: mat(:,:)
    contains
        procedure :: is_matrix                 => is_matrix_rpns   !! holds a matrix, not a number
        procedure :: set_matrix                => set_matrix_rpns  !! make it this matrix
        procedure :: get_matrix                => get_matrix_rpns  !! the matrix (0 by 0 if a number)
        procedure :: rows                      => rows_rpns        !! its rows (0 if a number)
        procedure :: cols                      => cols_rpns        !! its columns (0 if a number)
        procedure, private :: write_rpns
        generic, public    :: write(formatted) => write_rpns
        procedure :: get_value                 => get_value_rpns
        procedure :: set_value                 => set_value_rpns
        procedure :: is_integer                => is_integer_rpns
        procedure :: is_real                   => is_real_rpns
        procedure :: is_nonnegative_real       => is_nonnegative_real_rpns
        procedure :: is_cartesian              => is_cartesian_rpns
        procedure, private :: add_rpns
        generic, public    :: operator(+) => add_rpns
        procedure, private :: subtract_rpns
        generic, public    :: operator(-) => subtract_rpns
        procedure, private :: multiply_rpns
        generic, public    :: operator(*) => multiply_rpns
        procedure, private :: divide_rpns
        generic, public    :: operator(/) => divide_rpns
        procedure, private :: power_rpns
        generic, public    :: operator(**) => power_rpns
        procedure, private :: set_to_rpns
        generic, public    :: assignment(=) => set_to_rpns
    end type rpn_t
    
    type stack_t
        integer               :: ssize = STACK_SIZE
        type(rpn_t), private  :: sdata(STACK_SIZE)
        character(2), private :: legend(STACK_SIZE)
        integer, private      :: high_water = 0
    contains
        procedure, private :: push_stackt
        procedure, private :: push_all_stackt
        procedure, private :: push_r_stackt
        generic, public    :: push => push_stackt, push_all_stackt, push_r_stackt
        procedure          :: peek => peek_stackt
        procedure          :: pop  => pop_stackt
        procedure          :: set  => set_stackt
        procedure          :: clear => clear_stackt
        procedure          :: swap  => swap_stackt
        procedure          :: rotate_up  => rotate_up_stackt
        procedure          :: rotate_down  => rotate_down_stackt
        procedure          :: print => print_stackt
        procedure          :: get_size => get_size_stackt
        procedure          :: same => same_stackt        !! holds just what another stack holds
        procedure          :: finite => finite_stackt    !! holds no Infinity and no NaN
        procedure          :: set_legend => set_legend_stackt
    end type stack_t
    
    
    interface
        
        module subroutine set_legend_stackt(stk, legend)
            class(stack_t), intent(inout) :: stk
            character(len=2), intent(in)     :: legend(:)
        end subroutine set_legend_stackt
        pure module function get_size_stackt(stk) result(r)
            class(stack_t), intent(in) :: stk
            integer :: r
        end function get_size_stackt
        pure module function same_stackt(stk, other) result(r)
            class(stack_t), intent(in) :: stk, other
            logical :: r
        end function same_stackt
        pure module function finite_stackt(stk) result(r)
            class(stack_t), intent(in) :: stk
            logical :: r
        end function finite_stackt
        module subroutine print_stackt(stk, ve_mode)
            class(stack_t), intent(in) :: stk
            logical, intent(in)           :: ve_mode
        end subroutine print_stackt
        module subroutine push_stackt(stk, z)
            class(stack_t), intent(inout) :: stk
            type(rpn_t), intent(in) :: z
        end subroutine push_stackt
        module subroutine push_r_stackt(stk, x)
            class(stack_t), intent(inout) :: stk
            real(8), intent(in) :: x
        end subroutine push_r_stackt
        module subroutine push_all_stackt(stk, z, is_cart)
            class(stack_t), intent(inout) :: stk
            complex(8), intent(in) :: z
            logical, intent(in), optional :: is_cart
        end subroutine push_all_stackt
        module subroutine set_stackt(stk, z, idx)
            class(stack_t), intent(inout) :: stk
            type(rpn_t), intent(in) :: z
            integer, optional, intent(in) :: idx
        end subroutine set_stackt
        module function peek_stackt(stk, idx) result(r)
            class(stack_t), intent(in) :: stk
            integer, intent(in) :: idx 
            type(rpn_t) :: r
        end function peek_stackt
        module function pop_stackt(stk) result(r)
            class(stack_t), intent(inout) :: stk
            type(rpn_t) :: r
        end function pop_stackt
        module subroutine clear_stackt(stk)
            class(stack_t), intent(inout) :: stk
        end subroutine clear_stackt
        module subroutine swap_stackt(stk)
            class(stack_t), intent(inout) :: stk
        end subroutine swap_stackt
        module subroutine rotate_up_stackt(stk)
            class(stack_t), intent(inout) :: stk
        end subroutine rotate_up_stackt
        module subroutine rotate_down_stackt(stk)
            class(stack_t), intent(inout) :: stk
        end subroutine rotate_down_stackt
    end interface
    
    interface
        module subroutine write_rpns(se, unit, iotype, v_list, iostat, iomsg)
            class(rpn_t), intent(in)    :: se
            integer, intent(in)         :: unit
            character(*), intent(in)    :: iotype
            integer, intent(in)         :: v_list(:)
            integer, intent(out)        :: iostat
            character(*), intent(inout) :: iomsg
        end subroutine write_rpns
        pure module function is_matrix_rpns(this) result(r)
            class(rpn_t), intent(in) :: this
            logical :: r
        end function is_matrix_rpns
        pure module subroutine set_matrix_rpns(this, a)
            class(rpn_t), intent(inout) :: this
            complex(real64), intent(in) :: a(:,:)
        end subroutine set_matrix_rpns
        pure module function get_matrix_rpns(this) result(a)
            class(rpn_t), intent(in) :: this
            complex(real64), allocatable :: a(:,:)
        end function get_matrix_rpns
        pure module function rows_rpns(this) result(n)
            class(rpn_t), intent(in) :: this
            integer :: n
        end function rows_rpns
        pure module function cols_rpns(this) result(n)
            class(rpn_t), intent(in) :: this
            integer :: n
        end function cols_rpns
        pure module function is_integer_rpns(this) result(r)
            class(rpn_t), intent(in) :: this
            logical :: r
        end function is_integer_rpns
        pure module function is_cartesian_rpns(this) result(r)
            class(rpn_t), intent(in) :: this
            logical :: r
        end function is_cartesian_rpns
        pure module function is_real_rpns(this) result(r)
            class(rpn_t), intent(in) :: this
            logical :: r
        end function is_real_rpns
        pure module function is_nonnegative_real_rpns(this) result(r)
            class(rpn_t), intent(in) :: this
            logical :: r
        end function is_nonnegative_real_rpns
        module function get_value_rpns(this, is_cartesian) result(r)
            class(rpn_t), intent(in)       :: this
            logical, optional, intent(out) :: is_cartesian
            complex(8) :: r
        end function get_value_rpns
        pure module subroutine set_value_rpns(this, z, is_cartesian)
            class(rpn_t), intent(inout)      :: this
            complex(8), optional, intent(in) :: z
            logical, optional, intent(in)    :: is_cartesian
        end subroutine set_value_rpns
        module subroutine set_to_rpns(this, z)
            class(rpn_t), intent(inout) :: this
            type(rpn_t), intent(in) :: z
        end subroutine set_to_rpns
        module function add_rpns(a, b) result(r)
            class(rpn_t), intent(in) :: a
            type(rpn_t), intent(in)  :: b
            type(rpn_t) :: r
        end function add_rpns
        module function subtract_rpns(a, b) result(r)
            class(rpn_t), intent(in) :: a
            type(rpn_t), intent(in)  :: b
            type(rpn_t) :: r
        end function subtract_rpns
        module function multiply_rpns(a, b) result(r)
            class(rpn_t), intent(in) :: a
            type(rpn_t), intent(in)  :: b
            type(rpn_t) :: r
        end function multiply_rpns
        module function divide_rpns(a, b) result(r)
            class(rpn_t), intent(in) :: a
            type(rpn_t), intent(in)  :: b
            type(rpn_t) :: r
        end function divide_rpns
        module function power_rpns(this, x) result(r)
            class(rpn_t), intent(in) :: this
            real(8), intent(in) :: x
            type(rpn_t) :: r
        end function power_rpns        
    end interface
    
    real(8), parameter :: pi = 4*atan(1.0d0)
    real(8), parameter :: to_rad = pi/180
    real(8), parameter :: to_deg = 180/pi

    ! Decimal mode: 'POINT' (2.5, separator ',') or 'COMMA' (2,5, separator ';').
    ! The value is what the decimal= specifier takes. Point unless asked.
    character(5), private :: decimal = 'POINT'
    
    ! The last whole root taken (^/x): how many roots there are, which one is
    ! shown, and what gives any of them: the modulus, the angle of the first
    ! in radians, and the real root where real mode put one in its place
    integer, private :: nroots = 0
    integer, private :: current_root = 0
    real(8), private :: root_s = 0
    real(8), private :: root_theta0 = 0
    integer, private :: real_root_at = 0
    real(8), private :: real_root = 0
    
    character(9), private :: f_large
    character(12), private :: f_large3   ! f_large with a 3-digit exponent
    character(9), private :: f_small
    integer, private      :: dec_places = 6
    logical, private      :: int_display = .true.   ! whole numbers without places
    logical               :: degrees_mode = .true.
    logical               :: complex_mode = .false.
    real(8)               :: eps = 1.0d-14
    
    ! Functions interface
    interface
        module function add_fr(a,b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function add_fr

        module function hypot_fr(a,b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function hypot_fr

        module function subtract_fr(a,b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function subtract_fr
        
        module function multiply_fr(a,b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function multiply_fr
        
        module function divide_fr(a,b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function divide_fr

        module function power_fr(a, b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function power_fr
        
        module function percent_fr(a, b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t) :: r
            type(rpn_t), intent(in) :: b
        end function percent_fr
        
        !! The functions of one number (sin, ln, sqrt, 1/ ...) are rows of a
        !! table: the names of each, the kernel that works it out, whether
        !! it takes or gives an angle, and what it is of a matrix.
        !! function_index is the row a command names, 0 when it names none.
        module function function_index(name) result(op)
            character(*), intent(in) :: name
            integer :: op
        end function function_index

        !! Function `op` of a, which is in cartesian form
        module function apply_function(op, a) result(r)
            integer, intent(in)     :: op
            type(rpn_t), intent(in) :: a
            type(rpn_t) :: r
        end function apply_function

        !! How function `op` is had of a square matrix: one of MAT_*
        module function function_of_matrix(op) result(kind)
            integer, intent(in) :: op
            integer :: kind
        end function function_of_matrix

        module function ncr_fr(a, b) result(r)
            type(rpn_t), intent(in) :: a, b
            type(rpn_t) :: r
        end function ncr_fr

        module function npr_fr(a, b) result(r)
            type(rpn_t), intent(in) :: a, b
            type(rpn_t) :: r
        end function npr_fr
        
        module function root_fr(a, b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function root_fr
        
        module function atangent2_fr(a, b) result(r)
            type(rpn_t), intent(in) :: a
            type(rpn_t), intent(in) :: b
            type(rpn_t) :: r
        end function atangent2_fr
        
        module function round(x) result(r)
            real(8), intent(in) :: x
            real(8) ::r
        end function round
        
        module subroutine init()
        end subroutine init

        !! Select decimal-comma (.true.) or decimal-point (.false.) mode
        module subroutine set_decimal_comma(on)
            logical, intent(in) :: on
        end subroutine set_decimal_comma

        !! 'POINT' or 'COMMA', for the decimal= specifier
        module function decimal_mode() result(r)
            character(5) :: r
        end function decimal_mode

        !! The decimal mark of the current mode: '.' or ','
        module function decimal_mark() result(r)
            character(1) :: r
        end function decimal_mark

        !! Separator of complex parts and stats pairs: ',' or ';'
        module function value_separator() result(r)
            character(1) :: r
        end function value_separator

        module subroutine set_places(n)
            integer, intent(in) :: n
        end subroutine set_places
        
        module function get_places() result(r)
            integer :: r
        end function get_places
        
        module subroutine to_string(x, str)
            real(8), intent(in) :: x
            character(len=:), allocatable, intent(out) :: str
        end subroutine to_string

        !! Whole numbers shown without decimal places (ints / noints)
        module subroutine set_int_display(on)
            logical, intent(in) :: on
        end subroutine set_int_display

        module function get_int_display() result(r)
            logical :: r
        end function get_int_display

        !! A value as it is shown and can be typed back: a+bi, or r∠θ when
        !! not cartesian. full keeps every part that is not exactly zero.
        module function value_string(z, is_cart, full) result(str)
            complex(8), intent(in) :: z
            logical, intent(in)    :: is_cart, full
            character(len=:), allocatable :: str
        end function value_string
    end interface
         
    public
    
    interface to_polar
        module function to_polar_rpns(stk_z) result(r)
            type(rpn_t), intent(in) :: stk_z
            type(rpn_t) :: r
        end function to_polar_rpns
    end interface
    
    interface to_cartesian
        module function to_cartesian_rpns(stk_z) result(r)
            type(rpn_t), intent(in) :: stk_z
            type(rpn_t) :: r
        end function to_cartesian_rpns
    end interface
    
    abstract interface
        function binary_f(a,b) result(r)
            import
            type(rpn_t), intent(in) :: a, b
            type(rpn_t) :: r
        end function binary_f
    end interface
        
end module rpn_stack
