submodule (hp_program) hp_program_sm
    implicit none

    integer, parameter :: block_size = 32   ! steps added when the store is full

contains

    pure module function step_kind(token) result(kind)
        character(*), intent(in) :: token
        integer :: kind
        select case (token)
        case ('lbl');  kind = STEP_LBL
        case ('gto');  kind = STEP_GTO
        case ('gsb');  kind = STEP_GSB
        case ('rtn');  kind = STEP_RTN
        case ('stop'); kind = STEP_STOP
        case ('solve'); kind = STEP_SOLVE
        case ('integ'); kind = STEP_INTEG
        case default;  kind = STEP_CALC
        end select
    end function step_kind

    pure module function needs_label(kind) result(r)
        integer, intent(in) :: kind
        logical :: r
        r = kind == STEP_LBL .or. kind == STEP_GTO .or. kind == STEP_GSB .or. &
            kind == STEP_SOLVE .or. kind == STEP_INTEG
    end function needs_label

    pure module function step_word(kind) result(w)
        integer, intent(in) :: kind
        character(len=:), allocatable :: w
        select case (kind)
        case (STEP_LBL);   w = 'lbl'
        case (STEP_GTO);   w = 'gto'
        case (STEP_GSB);   w = 'gsb'
        case (STEP_SOLVE); w = 'solve'
        case (STEP_INTEG); w = 'integ'
        case default;      w = ''
        end select
    end function step_word

    ! Insert a step after the edit pointer, which moves onto it: with the
    ! pointer at the end, as it starts, steps are appended. A label may be
    ! defined only once. A changed program is no longer running.
    module subroutine record_program(this, kind, text, stat)
        class(program_t), intent(inout) :: this
        integer, intent(in)             :: kind
        character(*), intent(in)        :: text
        integer, intent(out)            :: stat
        type(step_t), allocatable :: bigger(:)

        stat = 0
        if (kind == STEP_LBL) then
            if (this%find(text) > 0) then
                stat = 1
                return
            end if
        end if
        if (.not. allocated(this%steps)) then
            allocate(this%steps(block_size))
        else if (this%n == size(this%steps)) then
            allocate(bigger(this%n + block_size))
            bigger(1:this%n) = this%steps
            call move_alloc(bigger, this%steps)
        end if
        associate (at => this%at_)
            this%steps(at+2:this%n+1) = this%steps(at+1:this%n)
            this%n = this%n + 1
            at = at + 1
            this%steps(at)%kind = kind
            this%steps(at)%text = text
        end associate
        this%changes_ = this%changes_ + 1
        call this%reset()
    end subroutine record_program

    ! Delete the step at the edit pointer, which moves back one
    module subroutine delete_program(this, stat)
        class(program_t), intent(inout) :: this
        integer, intent(out)            :: stat

        stat = merge(1, 0, this%at_ == 0)
        if (stat /= 0) return
        this%steps(this%at_:this%n-1) = this%steps(this%at_+1:this%n)
        this%n   = this%n - 1
        this%at_ = this%at_ - 1
        this%changes_ = this%changes_ + 1
        call this%reset()
    end subroutine delete_program

    module subroutine move_program(this, line, stat)
        class(program_t), intent(inout) :: this
        integer, intent(in)             :: line
        integer, intent(out)            :: stat

        stat = merge(0, 1, line >= 0 .and. line <= this%n)
        if (stat == 0) this%at_ = line
    end subroutine move_program

    pure module function at_program(this) result(line)
        class(program_t), intent(in) :: this
        integer :: line
        line = this%at_
    end function at_program

    ! A number that is different after every change to the steps, so that a
    ! listing can be known to be out of date
    pure module function changes_program(this) result(n)
        class(program_t), intent(in) :: this
        integer :: n
        n = this%changes_
    end function changes_program

    ! The program counter back one step, with nothing applied; the calls
    ! pending are kept
    module subroutine back_program(this)
        class(program_t), intent(inout) :: this
        this%pc_ = max(0, this%pc_ - 1)
    end subroutine back_program

    module subroutine clear_program(this)
        class(program_t), intent(inout) :: this
        if (allocated(this%steps)) deallocate(this%steps)
        this%n   = 0
        this%at_ = 0
        this%changes_ = this%changes_ + 1
        call this%reset()
    end subroutine clear_program

    pure module function size_program(this) result(n)
        class(program_t), intent(in) :: this
        integer :: n
        n = this%n
    end function size_program

    pure module function find_program(this, name) result(line)
        class(program_t), intent(in) :: this
        character(*), intent(in)     :: name
        integer :: line
        integer :: i
        line = 0
        do i = 1, this%n
            if (this%steps(i)%kind /= STEP_LBL) cycle
            if (this%steps(i)%text == name) then
                line = i
                return
            end if
        end do
    end function find_program

    ! Step i; past either end it is a return, as the end of the program is
    pure module function step_program(this, i) result(s)
        class(program_t), intent(in) :: this
        integer, intent(in)          :: i
        type(step_t) :: s
        if (i >= 1 .and. i <= this%n) then
            s%kind = this%steps(i)%kind
            s%text = this%steps(i)%text
        else
            s%kind = STEP_RTN
            s%text = 'rtn'
        end if
    end function step_program

    pure module function line_program(this, i) result(text)
        class(program_t), intent(in) :: this
        integer, intent(in)          :: i
        character(len=:), allocatable :: text
        character(len=12) :: num
        type(step_t) :: s

        write(num,'(i3.3)') i
        s = this%step(i)
        if (needs_label(s%kind)) then
            text = trim(num)//' '//step_word(s%kind)//' '//s%text
        else
            text = trim(num)//' '//s%text
        end if
    end function line_program

    pure module function pc_program(this) result(pc)
        class(program_t), intent(in) :: this
        integer :: pc
        pc = this%pc_
    end function pc_program

    pure module function depth_program(this) result(d)
        class(program_t), intent(in) :: this
        integer :: d
        d = this%sp
    end function depth_program

    module subroutine reset_program(this)
        class(program_t), intent(inout) :: this
        this%pc_ = 0
        this%sp  = 0
    end subroutine reset_program

    module subroutine start_program(this, line)
        class(program_t), intent(inout) :: this
        integer, intent(in)             :: line
        call this%reset()
        this%pc_ = line
    end subroutine start_program

    ! The one place the program counter and the return stack move while a
    ! program runs. A return with no call pending ends the program: back to
    ! the top.
    module subroutine advance_program(this, mode, target, stat)
        class(program_t), intent(inout) :: this
        integer, intent(in)             :: mode
        integer, intent(in)             :: target
        integer, intent(out)            :: stat

        stat = 0
        select case (mode)
        case (PC_NEXT)
            this%pc_ = this%pc_ + 1
        case (PC_SKIP)
            this%pc_ = this%pc_ + 2
        case (PC_JUMP)
            this%pc_ = target
        case (PC_CALL)
            if (this%sp >= RET_DEPTH) then
                stat = 1
            else
                this%sp = this%sp + 1
                this%ret(this%sp) = this%pc_ + 1
                this%pc_ = target
            end if
        case (PC_RETURN)
            if (this%sp == 0) then
                call this%reset()
            else
                this%pc_ = this%ret(this%sp)
                this%sp  = this%sp - 1
            end if
        end select
    end subroutine advance_program

    module subroutine unwind_program(this, depth, line)
        class(program_t), intent(inout) :: this
        integer, intent(in)             :: depth
        integer, intent(in)             :: line
        this%sp  = max(0, min(this%sp, depth))
        this%pc_ = line
    end subroutine unwind_program

end submodule hp_program_sm
