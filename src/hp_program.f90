!! The program store of the programmable side: recorded steps, labels, the
!! program counter and the return stack.
!!
!! A program is the tokens that would have been typed, held as numbered
!! steps. Most steps are ordinary calculator tokens (STEP_CALC) that the
!! calculator applies exactly as it applies live input; the store only
!! understands the few that concern the program's own structure: a label, a
!! jump, a call, a return and a stop. It knows nothing of the calculator, so
!! it can be tested on its own (utest_program.f90). calc_state owns the one
!! program and the loop that runs it.
!!
!! `advance` is the only procedure that moves the program counter or the
!! return stack once a program is running.
!!
!! Recording has its own place in the program, the edit pointer: a recorded
!! step goes in after it, and it can be moved (`move`) and the step under it
!! deleted (`delete`). It is apart from the program counter, so looking at
!! the program does not disturb a stopped run; changing the program does,
!! and resets the counter and the return stack.

module hp_program
    implicit none
    private

    ! What a step is
    integer, parameter, public :: STEP_CALC = 1  !! a calculator token
    integer, parameter, public :: STEP_LBL  = 2  !! lbl name
    integer, parameter, public :: STEP_GTO  = 3  !! gto name
    integer, parameter, public :: STEP_GSB  = 4  !! gsb name
    integer, parameter, public :: STEP_RTN  = 5  !! rtn
    integer, parameter, public :: STEP_STOP = 6  !! stop
    integer, parameter, public :: STEP_SOLVE = 7 !! solve name: a root of the function at a label
    integer, parameter, public :: STEP_INTEG = 8 !! integ name: its integral

    ! How the program counter moves after a step
    integer, parameter, public :: PC_NEXT   = 1  !! on to the next step
    integer, parameter, public :: PC_SKIP   = 2  !! a test was false: skip one
    integer, parameter, public :: PC_JUMP   = 3  !! gto
    integer, parameter, public :: PC_CALL   = 4  !! gsb: remember where to return
    integer, parameter, public :: PC_RETURN = 5  !! rtn

    !! Calls that may be pending at once: generous, but it stops a program
    !! that calls itself for ever
    integer, parameter, public :: RET_DEPTH = 256

    type, public :: step_t
        integer :: kind = STEP_CALC
        character(len=:), allocatable :: text    !! the token; for a kind that takes a label, the label
    end type step_t

    type, public :: program_t
        private
        type(step_t), allocatable :: steps(:)
        integer :: n   = 0                !! steps in use
        integer :: pc_ = 0                !! the current step; 0 is the top, before step 1
        integer :: ret(RET_DEPTH) = 0
        integer :: sp  = 0
        integer :: at_ = 0                !! the edit pointer; 0 is before step 1
        integer :: changes_ = 0           !! counts the changes to the steps
        logical, public :: recording = .false.
    contains
        procedure :: record     => record_program    !! insert a step after the edit pointer
        procedure :: delete     => delete_program    !! delete the step at the edit pointer
        procedure :: move       => move_program      !! put the edit pointer at a line
        procedure :: at         => at_program        !! the edit pointer
        procedure :: changes    => changes_program   !! how often the steps have changed
        procedure :: back       => back_program      !! the program counter back one step
        procedure :: clear      => clear_program     !! forget every step
        procedure :: size       => size_program      !! number of steps
        procedure :: find       => find_program      !! the line of a label, 0 if none
        procedure :: step       => step_program      !! step i
        procedure :: line       => line_program      !! step i as listed: '003 gto top'
        procedure :: pc         => pc_program        !! the current step
        procedure :: depth      => depth_program     !! calls pending
        procedure :: reset      => reset_program     !! back to the top, no calls pending
        procedure :: start      => start_program     !! reset, then stand at a line
        procedure :: advance    => advance_program   !! move on after a step
        procedure :: unwind     => unwind_program    !! back to a line and a depth of calls
    end type program_t

    public :: step_kind       !! what kind of step a token is
    public :: step_word       !! the word of a kind that takes a label
    public :: needs_label     !! true for the kinds followed by a label

    interface
        pure module function step_kind(token) result(kind)
            character(*), intent(in) :: token
            integer :: kind
        end function step_kind

        pure module function step_word(kind) result(w)
            integer, intent(in) :: kind
            character(len=:), allocatable :: w
        end function step_word

        pure module function needs_label(kind) result(r)
            integer, intent(in) :: kind
            logical :: r
        end function needs_label

        module subroutine record_program(this, kind, text, stat)
            class(program_t), intent(inout) :: this
            integer, intent(in)             :: kind
            character(*), intent(in)        :: text
            integer, intent(out)            :: stat   !! 0, or 1: the label exists
        end subroutine record_program

        module subroutine delete_program(this, stat)
            class(program_t), intent(inout) :: this
            integer, intent(out)            :: stat   !! 0, or 1: no step at the pointer
        end subroutine delete_program

        module subroutine move_program(this, line, stat)
            class(program_t), intent(inout) :: this
            integer, intent(in)             :: line   !! 0 to size()
            integer, intent(out)            :: stat   !! 0, or 1: no such line
        end subroutine move_program

        pure module function at_program(this) result(line)
            class(program_t), intent(in) :: this
            integer :: line
        end function at_program

        pure module function changes_program(this) result(n)
            class(program_t), intent(in) :: this
            integer :: n
        end function changes_program

        module subroutine back_program(this)
            class(program_t), intent(inout) :: this
        end subroutine back_program

        module subroutine clear_program(this)
            class(program_t), intent(inout) :: this
        end subroutine clear_program

        pure module function size_program(this) result(n)
            class(program_t), intent(in) :: this
            integer :: n
        end function size_program

        pure module function find_program(this, name) result(line)
            class(program_t), intent(in) :: this
            character(*), intent(in)     :: name
            integer :: line
        end function find_program

        pure module function step_program(this, i) result(s)
            class(program_t), intent(in) :: this
            integer, intent(in)          :: i
            type(step_t) :: s
        end function step_program

        pure module function line_program(this, i) result(text)
            class(program_t), intent(in) :: this
            integer, intent(in)          :: i
            character(len=:), allocatable :: text
        end function line_program

        pure module function pc_program(this) result(pc)
            class(program_t), intent(in) :: this
            integer :: pc
        end function pc_program

        pure module function depth_program(this) result(d)
            class(program_t), intent(in) :: this
            integer :: d
        end function depth_program

        module subroutine reset_program(this)
            class(program_t), intent(inout) :: this
        end subroutine reset_program

        module subroutine start_program(this, line)
            class(program_t), intent(inout) :: this
            integer, intent(in)             :: line
        end subroutine start_program

        module subroutine advance_program(this, mode, target, stat)
            class(program_t), intent(inout) :: this
            integer, intent(in)             :: mode     !! PC_*
            integer, intent(in)             :: target   !! the line, for PC_JUMP and PC_CALL
            integer, intent(out)            :: stat     !! 0, or 1: too many calls pending
        end subroutine advance_program

        !! Stand at a line with no more than `depth` calls pending: where a
        !! run was before it went off to evaluate a function
        module subroutine unwind_program(this, depth, line)
            class(program_t), intent(inout) :: this
            integer, intent(in)             :: depth
            integer, intent(in)             :: line
        end subroutine unwind_program
    end interface

end module hp_program
