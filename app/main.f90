module hp_version
    implicit none
    ! Build-provenance stamp (see android_build/stamp_exe.sh). A fresh build
    ! carries a 126-char field of '=' between two bars; once a build is approved
    ! it is overwritten IN PLACE (never rebuilt) with the source revision and
    ! build date. A bar-bounded run of 126 '=' cannot occur in real code or
    ! data, so the stamper locates the field unambiguously. VOLATILE stops the
    ! optimiser folding the initialiser away, so -V reads the patched bytes from
    ! memory rather than an inlined copy of the original.
    character(len=128), volatile, save :: hp_stamp = '|' // repeat('=',126) // '|'
end module hp_version

program hp15c
    use calc_state
    use linked_list
    use clib, only: install_exit_handlers
    use hp_sys, only: stdin_is_tty
    use hp_version, only: hp_stamp

    implicit none

    integer            :: ios, i
    character(1000)    :: buff
    integer            :: blen
    integer            :: argl, argc
    type(llist)        :: tokens
    logical            :: ok
    logical            :: have_expression
    logical            :: show_prompt
    logical            :: window
    character(len=100) :: msg

    ! Exit cleanly on Ctrl-C / Ctrl-\ instead of dumping core
    call install_exit_handlers()

    ! All calculator state (stack, registers, constants, modes) lives in
    ! the calc_state module; the program owns only the input/token layer.
    call state_init()

    ! No STOP: the program ends at END PROGRAM. flang reports the IEEE
    ! flags on STOP (stderr: "IEEE arithmetic exceptions signaled: INEXACT")
    ! on every exit; END PROGRAM is silent.
    run: block
        ! Interrogate argument list
        argc = command_argument_count()
        have_expression = .false.
        show_prompt = .true.
        window = .false.
        args: do i=1,argc
            call get_command_argument(i, buff, argl)
            if (buff(1:argl) == '-d') then
                call set_verbosity(1)
                cycle args

            else if (buff(1:argl) == '-c') then
                call set_complex_mode(.true.)
                cycle args

            else if (buff(1:argl) == '-fin') then
                call set_fin_mode(.true.)
                cycle args

            else if (buff(1:argl) == '-comma') then
                call set_comma_mode(.true.)
                cycle args

            else if (buff(1:argl) == '-v') then
                call set_verbose_mode(.true.)
                cycle args

            else if (buff(1:argl) == '-np') then
                show_prompt = .false.
                cycle args

            else if (buff(1:argl) == '-w') then
                window = .true.
                call set_listing(.true.)
                cycle args

            else if (buff(1:argl) == '-h') then
                call help
                exit run

            else if (buff(1:argl) == '-V') then
                write(*,'(a)') trim(hp_stamp(2:127))
                exit run

            end if

            have_expression = .true.

            ! Break the string up into a linked-list of tokens
            call tokenize(buff(1:argl))
            if (is_verbose()) call tokens%print

            ! Interpret each token as a command and apply it.  apply_command is a
            ! module procedure, so passing it here needs no static chain / trampoline
            ! (the reason the flang/Android build now works without an exec stack).
            ok = tokens%iterate(apply_command)

            call report_after_arg()

            ! Tidy
            call tokens%clear

            if (.not. ok) exit run

        end do args

        if (.not. have_expression) then
            call show_stack()
        end if

        ! Unit conversions confirm themselves only on interactive lines, so
        ! argument expressions (scripted use) keep their bare output
        call set_interactive(.true.)

        ! Someone is there, at the window or a terminal: a line typed while a
        ! program runs stops it and pse pauses. Lines from a file or a pipe
        ! are all waiting from the start, so there they must not.
        if (window) then
            call set_live(.true.)
        else
            call set_live(stdin_is_tty())
        end if

        ! Loop until quit
        all :do
            buff = ''
            if (show_prompt) then
                write(6,'(a)',advance='no') ':: '
            end if
            read(5,fmt='(a)',iostat=ios,iomsg=msg) buff
            if (is_iostat_end(ios)) then
                write(6,'(a)') ''        ! Ctrl-D / end of input: quit cleanly, like 'q'
                exit all
            else if (ios /= 0) then
                write(6,'(/a)') 'Command:['//trim(buff)//']'//'; '//msg
                cycle all
            end if

            buff = trim(adjustl(buff))
            blen = len_trim(buff)
            if (blen == 0) cycle all

            ! Tokenize input string
            call tokenize(buff(1:blen))
            ok = tokens%iterate(apply_command)
            if (.not. ok) exit all

            call report_after_line()
        end do all

        call tokens%clear
    end block run

contains

    subroutine tokenize(com)
        character(*), intent(in)      :: com
        integer                       :: start, end
        character(len=:), allocatable :: command

        call tokens%clear
        if (len_trim(com) == 0) then
            return
        end if
        start = 1
        ! Ensure there are no leading and trailing spaces. A brace or a
        ! bracket is a token wherever it stands: [[1 2][3 4]] is [ [ 1 2 ] [ 3 4 ] ]
        command = trim(adjustl(braces_apart(com)))
        end = index(command,' ')
        end = merge(len(command),end-1,end==0)
        do
            call tokens%append(command(start:end))
            if (end == len(command)) exit
            start = end + nsp(command(end+1:))
            end = index(command(start:),' ') - 1
            end = merge(len(command),end+start-1,end == -1)
        end do
    end subroutine tokenize

    ! The text with a space each side of every brace and bracket
    pure function braces_apart(text) result(spaced)
        character(*), intent(in)      :: text
        character(len=:), allocatable :: spaced
        integer :: i, n

        allocate(character(len=3*len(text)) :: spaced)
        n = 0
        do i = 1, len(text)
            if (scan(text(i:i), '{}[]') > 0) then
                spaced(n+1:n+3) = ' '//text(i:i)//' '
                n = n + 3
            else
                n = n + 1
                spaced(n:n) = text(i:i)
            end if
        end do
        spaced = spaced(1:n)
    end function braces_apart

    integer function nsp(command)
        implicit none
        character(*), intent(in) :: command
        integer :: i
        do i=1,len(command)
            if (command(i:i) /= ' ') then
                nsp = i
                return
            end if
        end do
        nsp = 0
    end function nsp

end program hp15c
