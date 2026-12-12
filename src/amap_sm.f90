submodule (amap) amap_sm
    implicit none

contains

    ! Where the name is held, 0 if it is not. A name longer than a key
    ! matches none (the comparison is of the whole name).
    pure function index_of(this, name) result(i)
        class(amap_t), intent(in) :: this
        character(*), intent(in)  :: name
        integer :: i
        i = 0
        if (allocated(this%keys)) i = findloc(this%keys == name, .true., dim=1)
    end function index_of

    pure module subroutine set_amap(this, name, v)
        class(amap_t), intent(inout) :: this
        character(*), intent(in)     :: name
        real(8), intent(in)          :: v
        character(KEY_LEN) :: key
        integer :: i

        i = index_of(this, name)
        if (i > 0) then
            this%values(i) = v
        else if (allocated(this%keys)) then
            key = name
            this%keys   = [this%keys, key]
            this%values = [this%values, v]
        else
            key = name
            this%keys   = [key]
            this%values = [v]
        end if
    end subroutine set_amap

    pure module function get_value_amap(this, name) result(v)
        class(amap_t), intent(in) :: this
        character(*), intent(in)  :: name
        real(8) :: v
        integer :: i
        i = index_of(this, name)
        if (i > 0) then
            v = this%values(i)
        else
            v = huge(0.0d0)
        end if
    end function get_value_amap

    pure module function contains_amap(this, name) result(r)
        class(amap_t), intent(in) :: this
        character(*), intent(in)  :: name
        logical :: r
        r = index_of(this, name) > 0
    end function contains_amap

    pure module subroutine clear_amap(this)
        class(amap_t), intent(inout) :: this
        if (allocated(this%keys)) deallocate(this%keys, this%values)
    end subroutine clear_amap

    pure module function size_amap(this) result(n)
        class(amap_t), intent(in) :: this
        integer :: n
        n = 0
        if (allocated(this%keys)) n = size(this%keys)
    end function size_amap

end submodule amap_sm
