!! Calculator state and command dispatch.
!!
!! Holds the calculator's mutable state (stack, memory registers, constants,
!! statistics buffers, sequence-entry state and display modes) at module scope,
!! and exposes the command dispatcher `apply_command` as a *module* procedure.
!!
!! This separation exists for a portability reason as much as a structural one.
!! When `apply_command` was an internal procedure of `program hp15c`, passing it
!! as a procedure argument to the token list forced gfortran/flang to build a
!! stack trampoline (executable code on the stack carrying the host static
!! chain). Android (W^X / SELinux) forbids an executable stack, so that build
!! could never run there. As a module procedure with its state reached by
!! use-association, no static chain is needed and no trampoline is generated.
!!
!! Rule for anything added here later: dispatch targets stay module procedures;
!! never register an internal procedure as a command action.


module calc_state
    use rpn_stack, rpn_s_init => init
    use amap, only: amap_t
    use hp_units, only: unit_targets_t
    use hp_program, only: program_t
    implicit none
    private

    ! ---- hoisted calculator state (module-private) --------------------------
    ! A stack of size 5 (x,y,z,s,t)
    type(stack_t)        :: stack
    integer, parameter   :: MEM_I = 10             !! the index memory, i
    type(rpn_t)          :: mem(0:MEM_I) = rpn_t()
    logical              :: flags(0:9) = .false.   !! sf, cf, fs?, fc?
    type(amap_t)         :: constants
    type(amap_t)         :: stats

    ! Sequence entry: in_sequence is 0 (none), 1 (collecting), 2 (just closed).
    integer              :: in_sequence = 0
    logical              :: stats_pending = .false. !! a table of results not yet shown
    logical              :: stats_stale = .false.   !! the data have changed since the results were worked out
    integer              :: n_seq = 0
    logical              :: seq_is_x = .true.
    logical              :: tmp_cmode
    real(8), allocatable :: x_seq(:), y_seq(:)

    ! undo: the stack and the data of the statistics as they were before
    ! the last token that changed either. `was` is the state when the last
    ! token began, `before` the one that undo puts back.
    type :: data_t
        real(8), allocatable :: x(:), y(:)
        integer              :: n = 0
        logical              :: is_x = .true.
        type(amap_t)         :: stats
        logical              :: stale = .false.
    end type data_t
    type(stack_t)        :: was_stack, before_stack
    type(data_t)         :: was_data, before_data
    logical              :: was_set = .false., before_set = .false.

    ! Matrix entry: '[' opens a matrix, [ [1 2] [3 4] ], or a single row,
    ! [ 1 2 3 ]. The elements are kept row after row in mat_buf until the
    ! last ']'.
    logical              :: mat_entry  = .false.   !! collecting a matrix
    logical              :: mat_in_row = .false.   !! inside a row
    logical              :: mat_flat   = .false.   !! a single row, [ 1 2 3 ]
    integer              :: mat_nrows  = 0         !! rows closed so far
    integer              :: mat_ncols  = 0         !! elements in the first row
    integer              :: mat_count  = 0         !! elements in the open row
    integer              :: mat_n      = 0         !! elements kept
    integer              :: mat_skip   = 0         !! brackets still open after a mistake
    complex(8), allocatable :: mat_buf(:)

    ! Display / diagnostic modes
    logical              :: veMode = .false.
    logical              :: fin_mode = .false.     !! finance: decimal arithmetic, amounts in whole display units
    logical              :: real_results = .false. !! rres: real operands may not give a complex result (real mode)
    integer, parameter   :: CLEAN = -1              !! tidy: to 15 significant digits, not to places
    integer              :: verbosity = 0
    logical              :: interactive = .false.  !! gates unit-conversion confirmations

    ! Unit conversion targets ('to mm', '→ kg'); pending_to: 'to' was the
    ! last token, so the next one is its target
    type(unit_targets_t) :: unit_to
    logical              :: pending_to = .false.

    ! The program (see hp_program) and the latches a step leaves for the
    ! loop that runs it. pending_ctl: 'lbl', 'gto' or 'gsb' was the last
    ! token, so the next one is its label (0: none).
    type(program_t)      :: prog
    integer              :: pending_ctl = 0
    logical              :: err_flag  = .false.    !! the token was reported with ???
    logical              :: skip_next = .false.    !! a test was false
    character(len=:), allocatable :: call_label    !! the token named this label

    ! A live session (the window, or a terminal) can stop a running program
    ! by sending a line, and pse pauses in one. The window is also sent the
    ! program listing whenever it has changed.
    logical              :: live         = .false.
    logical              :: listing      = .false.
    logical              :: running      = .false. !! a program is running freely
    logical              :: halt_request = .false. !! input arrived during a pse
    integer(8)           :: steps_run    = 0       !! steps since the session began
    integer              :: fn_depth     = 0       !! functions of solve and integ being run
    logical              :: fn_returned  = .false. !! the last of them came to its return
    integer              :: listed(3)    = 0       !! what the last listing showed

    ! ---- constants shared by the submodules ---------------------------------
    ! 'at' waits for its operand as lbl, gto and gsb wait for a label; this
    ! stands with the STEP_ kinds in pending_ctl
    integer, parameter :: CTL_AT = -1

    ! In place of a memory's digit or a label's name: the one whose number
    ! is in the index memory
    character(*), parameter :: INDIRECT = '(i)'

    ! A live run looks for input every so many steps; pse waits this long
    integer(8), parameter :: LOOK_EVERY = 1024_8
    integer, parameter    :: PSE_MS     = 1000

    ! The most rows or columns a matrix can have, typed or made by idn and zero
    integer, parameter :: MAT_MAX_DIM = 32

    ! ---- public API: the only surface the driver sees -----------------------
    public :: state_init        !! Populate constants, stack legend, default modes
    public :: apply_command     !! Dispatch one command token
    public :: help              !! Print the help text
    public :: show_stack        !! Print the stack honouring verbose mode
    public :: report_after_arg  !! End-of-expression reporting (command-line path)
    public :: report_after_line !! End-of-line reporting (interactive path)
    public :: set_verbosity     !! CLI -d
    public :: set_verbose_mode  !! CLI -v
    public :: set_complex_mode  !! CLI -c
    public :: set_comma_mode    !! CLI -comma
    public :: set_fin_mode      !! CLI -fin
    public :: is_verbose        !! True when token tracing is on
    public :: set_interactive   !! Driver: now reading interactive lines
    public :: set_live          !! Driver: input can stop a program, pse pauses
    public :: set_listing       !! CLI -w: send the program listing as it changes

    interface
        module subroutine state_init()
        end subroutine state_init

        module subroutine apply_command(command, ok)
            character(*), intent(in) :: command
            logical, intent(out)     :: ok    !! .false. asks the driver to stop
        end subroutine apply_command

        module subroutine help()
        end subroutine help

        module subroutine show_stack()
        end subroutine show_stack

        module subroutine report_after_arg()
        end subroutine report_after_arg

        module subroutine report_after_line()
        end subroutine report_after_line

        module subroutine set_verbosity(level)
            integer, intent(in) :: level
        end subroutine set_verbosity

        module subroutine set_verbose_mode(on)
            logical, intent(in) :: on
        end subroutine set_verbose_mode

        module subroutine set_complex_mode(on)
            logical, intent(in) :: on
        end subroutine set_complex_mode

        module subroutine set_comma_mode(on)
            logical, intent(in) :: on
        end subroutine set_comma_mode

        module subroutine set_fin_mode(on)
            logical, intent(in) :: on
        end subroutine set_fin_mode

        module function is_verbose() result(r)
            logical :: r
        end function is_verbose

        module subroutine set_interactive(on)
            logical, intent(in) :: on
        end subroutine set_interactive

        module subroutine set_live(on)
            logical, intent(in) :: on
        end subroutine set_live

        module subroutine set_listing(on)
            logical, intent(in) :: on
        end subroutine set_listing
    end interface

    ! ---- between the submodules: private to the calculator ------------------
    ! A procedure that one submodule has and another calls. Each is in the
    ! file named above it; the rest of a file's procedures are its own.
    interface
        ! ---- calc_state_sm.f90 ----

        module subroutine clear_latches()
        end subroutine clear_latches

        module subroutine report_error(text)
            character(*), intent(in) :: text
        end subroutine report_error

        module subroutine apply_calc(command, ok)
            character(*), intent(in) :: command
            logical, intent(out)     :: ok
        end subroutine apply_calc

        module function cartesian_value(z) result(w)
            type(rpn_t), intent(in) :: z
            complex(8)  :: w
        end function cartesian_value

        module function require_operands(n, command, matrix_ok) result(r)
            integer, intent(in)      :: n
            character(*), intent(in) :: command
            logical, intent(in), optional :: matrix_ok
            logical :: r
        end function require_operands

        module function require_matrix(command) result(r)
            character(*), intent(in) :: command
            logical :: r
        end function require_matrix

        module subroutine invoke_binary(action, command)
            procedure(binary_f), pointer, intent(in) :: action
            character(*), intent(in) :: command
        end subroutine invoke_binary

        module function real_only() result(r)
            logical :: r
        end function real_only

        module subroutine fin_tidy_x()
        end subroutine fin_tidy_x

        module subroutine invoke_unary(op, command)
            integer, intent(in)      :: op   !! a row of the function table
            character(*), intent(in) :: command
        end subroutine invoke_unary

        module function divisor_is_zero(command) result(r)
            character(*), intent(in) :: command
            logical :: r
        end function divisor_is_zero

        ! ---- calc_token_sm.f90 ----

        module subroutine calc_token(command, ok)
            character(*), intent(in) :: command
            logical, intent(out)     :: ok
        end subroutine calc_token

        ! ---- calc_program_sm.f90 ----

        module subroutine apply_control(kind, name, ok)
            integer, intent(in)      :: kind
            character(*), intent(in) :: name
            logical, intent(out)     :: ok
        end subroutine apply_control

        module subroutine record_step(kind, text)
            integer, intent(in)      :: kind
            character(*), intent(in) :: text
        end subroutine record_step

        module subroutine end_pending_ctl()
        end subroutine end_pending_ctl

        module subroutine delete_step()
        end subroutine delete_step

        module subroutine single_step(command, ok)
            character(*), intent(in) :: command
            logical, intent(out)     :: ok
        end subroutine single_step

        module subroutine show_recording()
        end subroutine show_recording

        module subroutine list_program()
        end subroutine list_program

        module subroutine send_listing()
        end subroutine send_listing

        recursive module subroutine run_program(ok, single, base)
            logical, intent(out) :: ok
            logical, intent(in), optional :: single
            integer, intent(in), optional :: base
        end subroutine run_program

        module subroutine apply_test(command)
            character(*), intent(in) :: command
        end subroutine apply_test

        module subroutine apply_counter(command, m)
            character(*), intent(in) :: command
            integer, intent(in)      :: m
        end subroutine apply_counter

        module function memory_named(spec, command, m) result(ok)
            character(*), intent(in) :: spec, command
            integer, intent(out)     :: m
            logical :: ok
        end function memory_named

        module function memory_is_number(m, command) result(r)
            integer, intent(in)      :: m
            character(*), intent(in) :: command
            logical :: r
        end function memory_is_number

        ! ---- calc_matrix_sm.f90 ----

        module function matrix_size(z, command, n) result(r)
            type(rpn_t), intent(in)  :: z
            character(*), intent(in) :: command
            integer, intent(out)     :: n
            logical :: r
        end function matrix_size

        module function element_index(z, limit, command, n) result(r)
            type(rpn_t), intent(in)  :: z
            integer, intent(in)      :: limit
            character(*), intent(in) :: command
            integer, intent(out)     :: n
            logical :: r
        end function element_index

        module function matrix_binary(op, command) result(done)
            character(1), intent(in) :: op
            character(*), intent(in) :: command
            logical :: done
        end function matrix_binary

        module subroutine singular_values(command)
            character(*), intent(in) :: command
        end subroutine singular_values

        module subroutine eigen_values(command)
            character(*), intent(in) :: command
        end subroutine eigen_values

        module function matrix_function(op, command) result(done)
            integer, intent(in)      :: op   !! a row of the function table
            character(*), intent(in) :: command
            logical :: done
        end function matrix_function

        module function matrix_unary(op, command) result(done)
            character(1), intent(in) :: op
            character(*), intent(in) :: command
            logical :: done
        end function matrix_unary

        module subroutine matrix_begin()
        end subroutine matrix_begin

        module subroutine matrix_token(command, taken)
            character(*), intent(in) :: command
            logical, intent(out)     :: taken
        end subroutine matrix_token

        module subroutine matrix_entry_over()
        end subroutine matrix_entry_over

        ! ---- calc_stats_sm.f90 ----

        module subroutine calculate_stats
        end subroutine calculate_stats

        module subroutine add_to_data(command)
            character(*), intent(in) :: command
        end subroutine add_to_data

        module subroutine list_token(command, taken, known)
            character(*), intent(in) :: command
            logical, intent(out)     :: taken, known
        end subroutine list_token

        module function stat_value(name, v) result(found)
            character(*), intent(in) :: name
            real(8), intent(out)     :: v
            logical :: found
        end function stat_value

        module subroutine need_stats()
        end subroutine need_stats

        module subroutine print_total()
        end subroutine print_total

        module subroutine clear_data()
        end subroutine clear_data

        module subroutine print_stats()
        end subroutine print_stats

        ! ---- calc_value_sm.f90 ----

        module subroutine toggle_degrees_mode(new_mode)
            logical, intent(in) :: new_mode
        end subroutine toggle_degrees_mode

        module function read_number(text, x) result(ok)
            character(*), intent(in) :: text
            real(8), intent(inout)   :: x
            logical :: ok
        end function read_number

        module function read_value(text, z, is_cart) result(ok)
            character(*), intent(in) :: text
            complex(8), intent(out)  :: z
            logical, intent(out)     :: is_cart
            logical :: ok
        end function read_value

        module subroutine tidy(level, places)
            integer, intent(in) :: level, places
        end subroutine tidy

        module subroutine tidy_value(zs, places)
            type(rpn_t), intent(inout) :: zs
            integer, intent(in)        :: places
        end subroutine tidy_value

        elemental module function tidied(z, places) result(w)
            complex(8), intent(in) :: z
            integer, intent(in)    :: places
            complex(8) :: w
        end function tidied

        module subroutine apply_whole(command)
            character(*), intent(in) :: command
        end subroutine apply_whole

        module subroutine apply_split(command)
            character(*), intent(in) :: command
        end subroutine apply_split

        module subroutine apply_mod(command)
            character(*), intent(in) :: command
        end subroutine apply_mod

        module subroutine apply_unit(command)
            character(*), intent(in) :: command
        end subroutine apply_unit

        module subroutine set_to(name)
            character(*), intent(in) :: name
        end subroutine set_to

        module subroutine end_pending_to()
        end subroutine end_pending_to
    end interface

end module calc_state
