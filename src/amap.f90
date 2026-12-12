! A map from a name to a real(8): the constants, and the results of the
! statistics
module amap
    implicit none
    private
    public :: amap_t

    integer, parameter :: KEY_LEN = 16   ! no name is as long

    type amap_t
        private
        character(KEY_LEN), allocatable :: keys(:)
        real(8), allocatable            :: values(:)
    contains
        procedure, public :: set       => set_amap         !! give a name a value
        procedure, public :: get_value => get_value_amap   !! its value; huge if it has none
        procedure, public :: contains  => contains_amap    !! is the name held
        procedure, public :: clear     => clear_amap
        procedure, public :: size      => size_amap        !! how many names
    end type amap_t

    interface
        pure module subroutine set_amap(this, name, v)
            class(amap_t), intent(inout) :: this
            character(*), intent(in)     :: name
            real(8), intent(in)          :: v
        end subroutine set_amap

        pure module function get_value_amap(this, name) result(v)
            class(amap_t), intent(in) :: this
            character(*), intent(in)  :: name
            real(8) :: v
        end function get_value_amap

        pure module function contains_amap(this, name) result(r)
            class(amap_t), intent(in) :: this
            character(*), intent(in)  :: name
            logical :: r
        end function contains_amap

        pure module subroutine clear_amap(this)
            class(amap_t), intent(inout) :: this
        end subroutine clear_amap

        pure module function size_amap(this) result(n)
            class(amap_t), intent(in) :: this
            integer :: n
        end function size_amap
    end interface

end module amap
