submodule (hp_sys) hp_sys_sm
    use, intrinsic :: iso_c_binding
    implicit none

#ifdef _WIN32
    ! Windows: the window runs hp on a pipe, which PeekNamedPipe can look
    ! into without reading. Anything else (a console, a file) is not looked
    ! at: nothing is ever waiting there, and a timed wait just takes its time.
    integer(c_int32_t), parameter :: STD_INPUT_HANDLE = -10_c_int32_t
    integer, parameter :: SLICE_MS = 20

    interface
        function GetStdHandle(n) bind(c, name='GetStdHandle') result(h)
            import :: c_int32_t, c_intptr_t
            integer(c_int32_t), value :: n
            integer(c_intptr_t) :: h
        end function GetStdHandle

        function PeekNamedPipe(h, buf, bufsize, nread, avail, left) &
                bind(c, name='PeekNamedPipe') result(ok)
            import :: c_int, c_int32_t, c_intptr_t, c_ptr
            integer(c_intptr_t), value      :: h
            type(c_ptr), value              :: buf
            integer(c_int32_t), value       :: bufsize
            type(c_ptr), value              :: nread
            integer(c_int32_t), intent(out) :: avail
            type(c_ptr), value              :: left
            integer(c_int) :: ok
        end function PeekNamedPipe

        subroutine win_sleep(ms) bind(c, name='Sleep')
            import :: c_int32_t
            integer(c_int32_t), value :: ms
        end subroutine win_sleep
    end interface
#else
    integer(c_short), parameter :: POLLIN = 1_c_short

    type, bind(c) :: pollfd_t
        integer(c_int)   :: fd      = 0
        integer(c_short) :: events  = POLLIN
        integer(c_short) :: revents = 0_c_short
    end type pollfd_t

    interface
        ! nfds_t is unsigned long in glibc and unsigned int in Android's
        ! libc: a long with a small value is read correctly as either
        function c_poll(fds, nfds, timeout) bind(c, name='poll') result(n)
            import :: c_int, c_long, pollfd_t
            type(pollfd_t), intent(inout) :: fds(*)
            integer(c_long), value        :: nfds
            integer(c_int), value         :: timeout
            integer(c_int) :: n
        end function c_poll

        function c_isatty(fd) bind(c, name='isatty') result(r)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: r
        end function c_isatty
    end interface
#endif

contains

#ifdef _WIN32
    module function input_waiting(ms) result(r)
        integer, intent(in) :: ms
        logical :: r
        integer(c_intptr_t) :: h
        integer(c_int32_t)  :: avail
        integer :: waited

        r = .false.
        h = GetStdHandle(STD_INPUT_HANDLE)
        waited = 0
        wait: do
            avail = 0
            if (PeekNamedPipe(h, c_null_ptr, 0_c_int32_t, c_null_ptr, avail, &
                              c_null_ptr) /= 0) r = avail > 0
            if (r .or. waited >= ms) exit wait
            call win_sleep(int(SLICE_MS, c_int32_t))
            waited = waited + SLICE_MS
        end do wait
    end function input_waiting

    module function stdin_is_tty() result(r)
        logical :: r
        r = .false.
    end function stdin_is_tty
#else
    module function input_waiting(ms) result(r)
        integer, intent(in) :: ms
        logical :: r
        type(pollfd_t) :: fds(1)

        r = .false.
        if (c_poll(fds, 1_c_long, int(ms, c_int)) > 0) then
            r = iand(fds(1)%revents, POLLIN) /= 0
        end if
    end function input_waiting

    module function stdin_is_tty() result(r)
        logical :: r
        r = c_isatty(0_c_int) /= 0
    end function stdin_is_tty
#endif

end submodule hp_sys_sm
