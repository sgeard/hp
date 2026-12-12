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
    use clib, only: install_exit_handlers
    use hp_sys, only: stdin_is_tty
    use hp_version, only: hp_stamp

    implicit none

    integer            :: ios, i
    character(len=:), allocatable :: buff
    integer            :: argl, argc
    ! One token of a line
    type token_t
        character(len=:), allocatable :: text
    end type token_t
    type(token_t), allocatable :: tokens(:)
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
            ! Its length first: an argument may be any length (a matrix)
            call get_command_argument(i, length=argl)
            if (allocated(buff)) deallocate(buff)
            allocate(character(len=argl) :: buff)
            call get_command_argument(i, buff)
            if (buff == '-d') then
                call set_verbosity(1)
                cycle args

            else if (buff == '-c') then
                call set_complex_mode(.true.)
                cycle args

            else if (buff == '-fin') then
                call set_fin_mode(.true.)
                cycle args

            else if (buff == '-comma') then
                call set_comma_mode(.true.)
                cycle args

            else if (buff == '-v') then
                call set_verbose_mode(.true.)
                cycle args

            else if (buff == '-np') then
                show_prompt = .false.
                cycle args

            else if (buff == '-w') then
                window = .true.
                call set_listing(.true.)
                cycle args

            else if (buff == '-h' .or. buff == '--help') then
                call help
                exit run

            else if (buff == '-V' .or. buff == '--version') then
                write(*,'(a)') trim(hp_stamp(2:127))
                exit run

            end if

            have_expression = .true.

            ! Break the string up into its tokens
            call tokenize(buff)
            if (is_verbose()) call print_tokens()

            ! Interpret each token as a command and apply it
            ok = apply_tokens()

            call report_after_arg()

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
            if (show_prompt) then
                write(6,'(a)',advance='no') ':: '
            end if
            call read_line(buff, ios, msg)
            if (is_iostat_end(ios)) then
                write(6,'(a)') ''        ! Ctrl-D / end of input: quit cleanly, like 'q'
                exit all
            else if (ios /= 0) then
                ! Input that cannot be read will not be readable next time
                ! either (a directory, a closed descriptor): the session ends
                write(6,'(/a)') 'Command:['//buff//']'//'; '//trim(msg)
                exit all
            end if

            buff = trim(adjustl(buff))
            if (len(buff) == 0) cycle all

            ! Tokenize input string
            call tokenize(buff)
            ok = apply_tokens()
            if (.not. ok) exit all

            call report_after_line()
        end do all

    end block run

contains

    ! One line of input, whatever its length (a 32 by 32 matrix typed on a
    ! line is several thousand characters). ios is 0, end of file, or the
    ! error; a last line with no newline is still a line.
    subroutine read_line(line, ios, msg)
        character(len=:), allocatable, intent(out) :: line
        integer, intent(out)                       :: ios
        character(*), intent(inout)                :: msg
        character(len=256) :: chunk
        character(len=:), allocatable :: buffer, bigger
        integer :: n, used

        ! The buffer doubles as it fills: joining chunk to the line each
        ! time round copied the line every 256 characters, and overran the
        ! stack under flang and aof at about 65,000
        allocate(character(len=4*len(chunk)) :: buffer)
        used = 0
        msg  = ''
        do
            n = 0
            read(5,'(a)',advance='no',iostat=ios,iomsg=msg,size=n) chunk
            if (ios == 0) n = len(chunk)
            if (ios /= 0 .and. .not. is_iostat_eor(ios)) then
                if (is_iostat_end(ios) .and. used > 0) ios = 0
                exit
            end if
            if (used + n > len(buffer)) then
                allocate(character(len=2*len(buffer)) :: bigger)
                bigger(1:used) = buffer(1:used)
                call move_alloc(bigger, buffer)
            end if
            buffer(used+1:used+n) = chunk(1:n)
            used = used + n
            if (ios /= 0) then
                ios = 0
                exit
            end if
        end do
        allocate(character(len=used) :: line)
        line(1:used) = buffer(1:used)
    end subroutine read_line

    ! The line broken into its tokens
    subroutine tokenize(com)
        character(*), intent(in)      :: com
        character(len=:), allocatable :: command
        integer                       :: i, k, last

        ! No leading or trailing spaces. A brace or a bracket is a token
        ! wherever it stands: [[1 2][3 4]] is [ [ 1 2 ] [ 3 4 ] ]
        command = trim(adjustl(braces_apart(com)))
        if (allocated(tokens)) deallocate(tokens)
        k = 0
        do i = 1, len(command)
            if (starts_token(command, i)) k = k + 1
        end do
        allocate(tokens(k))
        k = 0
        do i = 1, len(command)
            if (.not. starts_token(command, i)) cycle
            last = index(command(i:), ' ')
            last = merge(len(command), i + last - 2, last == 0)
            k = k + 1
            tokens(k)%text = command(i:last)
        end do
    end subroutine tokenize

    ! A token starts at a character that is not a space and follows one
    pure function starts_token(text, i) result(r)
        character(*), intent(in) :: text
        integer, intent(in)      :: i
        logical :: r
        r = text(i:i) /= ' '
        if (r .and. i > 1) r = text(i-1:i-1) == ' '
    end function starts_token

    ! Each token of the line applied in turn; false when one ends the session
    function apply_tokens() result(ok)
        logical :: ok
        integer :: k
        ok = .true.
        do k = 1, size(tokens)
            call apply_command(tokens(k)%text, ok)
            if (.not. ok) exit
        end do
    end function apply_tokens

    subroutine print_tokens()
        integer :: k
        write(*,'(a)') 'Tokens:'
        if (size(tokens) == 0) write(*,'(a)') ' *** none found ***'
        do k = 1, size(tokens)
            write(*,'(4x,a)') tokens(k)%text
        end do
    end subroutine print_tokens

    ! The text with a space each side of every brace and bracket, and a space
    ! for each tab (pasted columns): the space is the one separator
    pure function braces_apart(text) result(spaced)
        character(*), intent(in)      :: text
        character(len=:), allocatable :: spaced
        integer :: i, n

        allocate(character(len=3*len(text)) :: spaced)
        n = 0
        do i = 1, len(text)
            if (text(i:i) == achar(9)) then
                n = n + 1
                spaced(n:n) = ' '
            else if (scan(text(i:i), '{}[]') > 0) then
                spaced(n+1:n+3) = ' '//text(i:i)//' '
                n = n + 3
            else
                n = n + 1
                spaced(n:n) = text(i:i)
            end if
        end do
        spaced = spaced(1:n)
    end function braces_apart

end program hp15c
