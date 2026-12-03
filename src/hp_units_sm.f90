! Implementation of the imperial -> metric conversions.
!
! The table below is the single source of truth for unit names. Each entry
! carries the canonical unit id (aliases share one), the kind (which is also
! the index of the metric target label), and the affine map to the target:
!     metric = (imperial + offset) * factor
! The offset is non-zero only for temperature. Temperature is its own kind
! with a single unit, so the "same kind, no repeats" rules already forbid it
! in a composite and the offset is applied to one pair only.
!
! The parser works on bytes: '°' (UTF-8 C2 B0) is neither a digit nor '.',
! so '°F' falls inside a unit run with no special handling.
submodule (hp_units) hp_units_sm
    implicit none

    ! Kinds, doubling as indices into target_labels
    integer, parameter :: K_LENGTH = 1, K_MASS = 2, K_VOLUME = 3, K_AREA = 4, K_TEMP = 5
    character(len=3), parameter :: target_labels(5) = &
        [character(len=3) :: 'm', 'kg', 'L', 'ha', '°C']

    type unit_def_t
        character(len=4) :: name    !! as typed; '°F' is 3 bytes in UTF-8
        integer          :: id      !! canonical unit: aliases share an id
        integer          :: kind
        real(real64)     :: factor
        real(real64)     :: offset
    end type unit_def_t

    integer, parameter :: N_IDS = 12

    ! Positional constructors only (ifx swaps character components given by keyword).
    ! Factors are exact by definition.
    type(unit_def_t), parameter :: table(*) = [                              &
        unit_def_t('in',    1, K_LENGTH, 0.0254d0,          0.0d0),         &
        unit_def_t('"',     1, K_LENGTH, 0.0254d0,          0.0d0),         &
        unit_def_t('ft',    2, K_LENGTH, 0.3048d0,          0.0d0),         &
        unit_def_t("'",     2, K_LENGTH, 0.3048d0,          0.0d0),         &
        unit_def_t('yd',    3, K_LENGTH, 0.9144d0,          0.0d0),         &
        unit_def_t('mi',    4, K_LENGTH, 1609.344d0,        0.0d0),         &
        unit_def_t('oz',    5, K_MASS,   0.028349523125d0,  0.0d0),         &
        unit_def_t('lb',    6, K_MASS,   0.45359237d0,      0.0d0),         &
        unit_def_t('st',    7, K_MASS,   6.35029318d0,      0.0d0),         &
        unit_def_t('floz',  8, K_VOLUME, 0.0284130625d0,    0.0d0),         &
        unit_def_t('pt',    9, K_VOLUME, 0.56826125d0,      0.0d0),         &
        unit_def_t('gal',  10, K_VOLUME, 4.54609d0,         0.0d0),         &
        unit_def_t('acre', 11, K_AREA,   0.40468564224d0,   0.0d0),         &
        unit_def_t('degF', 12, K_TEMP,   5.0d0/9.0d0,     -32.0d0),         &
        unit_def_t('°F',   12, K_TEMP,   5.0d0/9.0d0,     -32.0d0)          &
    ]

    character(len=*), parameter :: digits = '0123456789'

contains

    ! ---- quantity_t bindings ------------------------------------------------

    pure module function ok_quantity(this) result(r)
        class(quantity_t), intent(in) :: this
        logical :: r
        r = this%status == Q_OK
    end function ok_quantity

    pure module function label_quantity(this) result(r)
        class(quantity_t), intent(in) :: this
        character(len=:), allocatable :: r
        if (this%status == Q_OK) then
            r = trim(target_labels(this%ukind))
        else
            r = ''
        end if
    end function label_quantity

    pure module function reason_quantity(this) result(r)
        class(quantity_t), intent(in) :: this
        character(len=:), allocatable :: r
        select case (this%status)
        case (Q_UNKNOWN_UNIT)
            r = 'unknown unit'
        case (Q_MIXED_UNITS)
            r = 'mixed units'
        case (Q_REPEATED_UNIT)
            r = 'repeated unit'
        case default
            r = ''
        end select
    end function reason_quantity

    ! ---- conversions ----------------------------------------------------------

    pure module function parse_quantity(token, mark) result(q)
        character(*), intent(in) :: token
        character(1), intent(in), optional :: mark
        type(quantity_t) :: q
        character(len=len(digits)+1) :: numchars   ! digits and the decimal mark
        character(5)     :: dmode                  ! for the decimal= specifier
        integer          :: n, pos, num_len, unit_len, idx, ios
        real(real64)     :: sgn, v
        logical          :: seen(N_IDS)
        type(unit_def_t) :: u    ! a copy: gfortran 16 cannot associate to a parameter element

        q = quantity_t()
        seen = .false.
        numchars = digits//'.'
        if (present(mark)) numchars = digits//mark
        dmode = merge('COMMA', 'POINT', numchars(len(numchars):) == ',')
        n = len_trim(token)
        if (n == 0) return

        sgn = 1
        pos = 1
        select case (token(1:1))
        case ('-')
            sgn = -1
            pos = 2
        case ('+')
            pos = 2
        end select

        ! Each pass consumes one number+unit pair. The first pair decides
        ! whether this is a quantity at all (q%ukind still 0 until it does).
        pairs: do while (pos <= n)
            associate (rest => token(pos:n))
                num_len = verify(rest, numchars) - 1
                if (num_len < 0) num_len = len(rest)
                unit_len = scan(rest(num_len+1:), numchars) - 1
                if (unit_len < 0) unit_len = len(rest) - num_len

                if (.not. is_number(rest(1:num_len), numchars(len(numchars):))) then
                    q = quantity_t()
                    return
                end if

                idx = find_unit(rest(num_len+1:num_len+unit_len))
                if (idx == 0) then
                    if (q%ukind == 0) then
                        q = quantity_t()        ! e.g. 12, 1e3, 1d3: not ours
                    else
                        q%status = Q_UNKNOWN_UNIT
                    end if
                    return
                end if

                u = table(idx)
                if (q%ukind == 0) then
                    q%ukind = u%kind
                else if (u%kind /= q%ukind) then
                    q%status = Q_MIXED_UNITS
                    return
                end if
                if (seen(u%id)) then
                    q%status = Q_REPEATED_UNIT
                    return
                end if
                seen(u%id) = .true.

                read(rest(1:num_len), *, decimal=dmode, iostat=ios) v
                if (ios /= 0) then
                    q = quantity_t()
                    return
                end if
                ! The sign applies to the whole imperial quantity
                q%value = q%value + (sgn*v + u%offset)*u%factor

                pos = pos + num_len + unit_len
            end associate
        end do pairs

        ! A bare sign has no pair at all
        if (q%ukind /= 0) q%status = Q_OK
    end function parse_quantity

    pure module function is_real_literal(text, mark) result(r)
        character(*), intent(in) :: text
        character(1), intent(in) :: mark
        logical :: r
        integer :: first, e, x1

        r = .false.
        if (len(text) == 0) return
        first = merge(2, 1, scan(text(1:1), '+-') == 1)
        associate (body => text(first:))
            if (len(body) == 0) return
            select case (lower(body))
            case ('inf', 'infinity', 'nan')
                r = .true.
                return
            end select
            e = scan(body, 'eEdD')
            if (e == 0) then
                r = is_number(body, mark)
                return
            end if
            ! exponent: a letter, an optional sign, then digits only
            x1 = e + merge(2, 1, scan(body(e+1:min(e+1,len(body))), '+-') == 1)
            if (x1 > len(body)) return
            r = is_number(body(1:e-1), mark) .and. verify(body(x1:), digits) == 0
        end associate
    end function is_real_literal

    pure module function is_unit(name) result(r)
        character(*), intent(in) :: name
        logical :: r
        r = find_unit(name) /= 0
    end function is_unit

    pure module function convert_unit(name, x) result(q)
        character(*), intent(in) :: name
        real(real64), intent(in) :: x
        type(quantity_t) :: q
        integer :: idx
        q = quantity_t()
        idx = find_unit(name)
        if (idx == 0) then
            q%status = Q_UNKNOWN_UNIT
            return
        end if
        q%value  = (x + table(idx)%offset)*table(idx)%factor
        q%ukind  = table(idx)%kind
        q%status = Q_OK
    end function convert_unit

    pure module function convert_unit_c(name, z) result(w)
        character(*), intent(in)    :: name
        complex(real64), intent(in) :: z
        complex(real64) :: w
        integer :: idx
        idx = find_unit(name)
        if (idx == 0) then
            w = z
            return
        end if
        w = (z + table(idx)%offset)*table(idx)%factor
    end function convert_unit_c

    pure module function unit_names() result(r)
        character(len=:), allocatable :: r
        integer :: i
        r = trim(table(1)%name)
        do i = 2, size(table)
            r = r//' '//trim(table(i)%name)
        end do
    end function unit_names

    ! ---- private helpers ------------------------------------------------------

    ! Index of name in the table, 0 when absent. Matching is whole-name and
    ! case-sensitive; '' and anything longer than a table name never match.
    pure function find_unit(name) result(idx)
        character(*), intent(in) :: name
        integer :: idx
        idx = 0
        if (len(name) == 0 .or. len(name) > len(table(1)%name)) return
        idx = findloc(table%name, name, dim=1)
    end function find_unit

    ! digits [ mark [digits] ] | mark digits : nothing but digits and the mark,
    ! at least one digit, at most one mark
    pure function is_number(s, mark) result(r)
        character(*), intent(in) :: s
        character(1), intent(in) :: mark
        logical :: r
        r = verify(s, digits//mark) == 0 .and. scan(s, digits) > 0 .and. &
            index(s, mark) == index(s, mark, back=.true.)
    end function is_number

    ! ASCII lower case of a short word
    pure function lower(s) result(r)
        character(*), intent(in) :: s
        character(len=len(s))    :: r
        integer :: i
        do i = 1, len(s)
            r(i:i) = merge(achar(iachar(s(i:i)) + 32), s(i:i), s(i:i) >= 'A' .and. s(i:i) <= 'Z')
        end do
    end function lower

end submodule hp_units_sm
