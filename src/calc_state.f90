!! Calculator state and command dispatch.
!!
!! Holds the calculator's mutable state (stack, memory registers, constants,
!! statistics buffers, sequence-entry state and display modes) at module scope,
!! and exposes the command dispatcher `apply_command` as a *module* procedure.
!!
!! This separation exists for a portability reason as much as a structural one.
!! When `apply_command` was an internal procedure of `program hp15c`, passing it
!! as a procedure argument to `llist%iterate` forced gfortran/flang to build a
!! stack trampoline (executable code on the stack carrying the host static
!! chain). Android (W^X / SELinux) forbids an executable stack, so that build
!! could never run there. As a module procedure with its state reached by
!! use-association, no static chain is needed and no trampoline is generated.
!!
!! Rule for anything added here later: dispatch targets stay module procedures;
!! never register an internal procedure as a command action.

#if (defined(__GFORTRAN__) || defined(__flang__)) && !defined(NO_PDT)
#   define NO_PDT
#endif

module calc_state
    use rpn_stack, rpn_s_init => init
    use amap, only: amap_t
    use hp_units, only: unit_targets_t
    use hp_program, only: program_t
    implicit none
    private

    ! ---- hoisted calculator state (module-private) --------------------------
    ! A stack of size 5 (x,y,z,s,t). The flang/Android build uses the
    ! non-parameterised stack_t; ifx/gfortran use the PDT form.
#ifdef NO_PDT
    type(stack_t)        :: stack
#else
    type(stack_t(5))     :: stack
#endif
    integer, parameter   :: MEM_I = 10             !! the index memory, i
    type(rpn_t)          :: mem(0:MEM_I) = rpn_t()
    logical              :: flags(0:9) = .false.   !! sf, cf, fs?, fc?
    type(amap_t)         :: constants
    type(amap_t)         :: stats

    ! Sequence entry: in_sequence is 0 (none), 1 (collecting), 2 (just closed).
    integer              :: in_sequence = 0
    integer              :: n_seq = 0
    logical              :: seq_is_x
    logical              :: tmp_cmode
    real(8), allocatable :: x_seq(:), y_seq(:)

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

    ! ---- public API: the only surface the driver sees -----------------------
    public :: state_init        !! Populate constants, stack legend, default modes
    public :: apply_command     !! Dispatch one command token (matches llist command_fun)
    public :: help              !! Print the help text
    public :: show_stack        !! Print the stack honouring verbose mode
    public :: report_after_arg  !! End-of-expression reporting (command-line path)
    public :: report_after_line !! End-of-line reporting (interactive path)
    public :: set_verbosity     !! CLI -d
    public :: set_verbose_mode  !! CLI -v
    public :: set_complex_mode  !! CLI -c
    public :: set_comma_mode    !! CLI -comma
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

end module calc_state
