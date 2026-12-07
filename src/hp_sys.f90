!! The two things hp asks of the operating system about its standard input:
!! whether a line is waiting there, and whether it is a terminal.
module hp_sys
    implicit none
    private

    public :: input_waiting   !! is there input to read, now or within a time?
    public :: stdin_is_tty    !! is standard input a terminal?

    interface
        !! True as soon as standard input has something to read, false if
        !! `ms` milliseconds pass first (0: just look). End of input is not
        !! input.
        module function input_waiting(ms) result(r)
            integer, intent(in) :: ms
            logical :: r
        end function input_waiting

        module function stdin_is_tty() result(r)
            logical :: r
        end function stdin_is_tty
    end interface

end module hp_sys
