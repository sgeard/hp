! Implementation of the imperial -> metric conversions.
!
! The tables below are the single source of truth for unit names. Each
! imperial entry carries the canonical unit id (aliases share one), the kind,
! and the affine map to the kind's base metric unit (m kg L ha °C):
!     metric = (imperial + offset) * factor
! Each metric entry carries its kind and its size in the base unit; the
! value shown is the base value divided by that.
! The offset is non-zero only for temperature. Temperature is its own kind
! with a single unit, so the "same kind, no repeats" rules already forbid it
! in a composite and the offset is applied to one pair only.
!
! The parser works on bytes: '°' (UTF-8 C2 B0) is neither a digit nor '.',
! so '°F' falls inside a unit run with no special handling.
submodule (hp_units) hp_units_sm
    implicit none

    ! Kinds, doubling as indices into unit_targets_t%pick
    integer, parameter :: K_LENGTH = 1, K_MASS = 2, K_VOLUME = 3, K_AREA = 4, K_TEMP = 5

    type metric_def_t
        character(len=3) :: name    !! '°C' is 3 bytes in UTF-8
        integer          :: kind
        real(real64)     :: size    !! in the kind's base unit
    end type metric_def_t

    type(metric_def_t), parameter :: metric(*) = [                           &
        metric_def_t('mm', K_LENGTH, 1.0d-3),                                 &
        metric_def_t('cm', K_LENGTH, 1.0d-2),                                 &
        metric_def_t('m',  K_LENGTH, 1.0d0),                                  &
        metric_def_t('km', K_LENGTH, 1.0d3),                                  &
        metric_def_t('g',  K_MASS,   1.0d-3),                                 &
        metric_def_t('kg', K_MASS,   1.0d0),                                  &
        metric_def_t('mL', K_VOLUME, 1.0d-3),                                 &
        metric_def_t('ml', K_VOLUME, 1.0d-3),                                 &
        metric_def_t('L',  K_VOLUME, 1.0d0),                                  &
        metric_def_t('l',  K_VOLUME, 1.0d0),                                  &
        metric_def_t('ha', K_AREA,   1.0d0),                                  &
        metric_def_t('°C', K_TEMP,   1.0d0)                                   &
    ]
    !! the default target per kind: m kg L ha °C
    integer, parameter :: default_pick(5) = [3, 6, 9, 11, 12]

    character(len=*), parameter :: arrow = '→'   !! 3 bytes in UTF-8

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
            r = trim(metric(this%target)%name)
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

    ! ---- unit_targets_t bindings ---------------------------------------------

    pure module subroutine set_target(this, name, ok)
        class(unit_targets_t), intent(inout) :: this
        character(*), intent(in) :: name
        logical, intent(out) :: ok
        integer :: m
        m = find_metric(name)
        ok = m /= 0
        if (ok) this%pick(metric(m)%kind) = m
    end subroutine set_target

    pure module function target_names(this) result(r)
        class(unit_targets_t), intent(in) :: this
        character(len=:), allocatable :: r
        r = trim(metric(chosen(K_LENGTH, this))%name)//' '// &
            trim(metric(chosen(K_MASS, this))%name)//' '//   &
            trim(metric(chosen(K_VOLUME, this))%name)
    end function target_names

    ! ---- conversions ----------------------------------------------------------

    pure module function parse_quantity(token, mark, to) result(q)
        character(*), intent(in) :: token
        character(1), intent(in), optional :: mark
        type(unit_targets_t), intent(in), optional :: to
        type(quantity_t) :: q
        character(len=len(digits)+1) :: numchars   ! digits and the decimal mark
        character(5)     :: dmode                  ! for the decimal= specifier
        integer          :: n, pos, num_len, unit_len, idx, ios, over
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

                ! a unit, or (ending the quantity) a unit and its target
                idx = find_unit(rest(num_len+1:num_len+unit_len))
                over = 0
                if (idx == 0) then
                    call split_target(rest(num_len+1:num_len+unit_len), idx, over)
                    if (num_len + unit_len < len(rest)) idx = 0
                end if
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
                if (over /= 0) then
                    if (metric(over)%kind /= u%kind) then
                        q%status = Q_MIXED_UNITS
                        return
                    end if
                    q%target = over
                end if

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
        if (q%ukind /= 0) then
            if (q%target == 0) q%target = chosen(q%ukind, to)
            q%value = q%value/metric(q%target)%size
            q%status = Q_OK
        end if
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
        integer :: idx, over
        call unit_and_target(name, idx, over)
        r = idx /= 0
    end function is_unit

    pure module function convert_unit(name, x, to) result(q)
        character(*), intent(in) :: name
        real(real64), intent(in) :: x
        type(unit_targets_t), intent(in), optional :: to
        type(quantity_t) :: q
        integer :: idx, over
        q = quantity_t()
        call unit_and_target(name, idx, over)
        if (idx == 0) then
            q%status = Q_UNKNOWN_UNIT
            return
        end if
        q%ukind = table(idx)%kind
        if (over /= 0) then
            if (metric(over)%kind /= q%ukind) then
                q%status = Q_MIXED_UNITS
                return
            end if
            q%target = over
        else
            q%target = chosen(q%ukind, to)
        end if
        q%value  = (x + table(idx)%offset)*table(idx)%factor/metric(q%target)%size
        q%status = Q_OK
    end function convert_unit

    pure module function convert_unit_c(name, z, to) result(w)
        character(*), intent(in)    :: name
        complex(real64), intent(in) :: z
        type(unit_targets_t), intent(in), optional :: to
        complex(real64) :: w
        integer :: idx, over, m
        w = z
        call unit_and_target(name, idx, over)
        if (idx == 0) return
        m = over
        if (m == 0) m = chosen(table(idx)%kind, to)
        if (metric(m)%kind /= table(idx)%kind) return
        w = (z + table(idx)%offset)*table(idx)%factor/metric(m)%size
    end function convert_unit_c

    pure module function unit_names() result(r)
        character(len=:), allocatable :: r
        integer :: i
        r = trim(table(1)%name)
        do i = 2, size(table)
            r = r//' '//trim(table(i)%name)
        end do
    end function unit_names

    pure module function metric_names() result(r)
        character(len=:), allocatable :: r
        integer :: i
        r = trim(metric(1)%name)
        do i = 2, size(metric)
            r = r//' '//trim(metric(i)%name)
        end do
    end function metric_names

    ! ---- private helpers ------------------------------------------------------

    ! The target for kind k: to's choice, else the default
    pure function chosen(k, to) result(m)
        integer, intent(in) :: k
        class(unit_targets_t), intent(in), optional :: to
        integer :: m
        m = default_pick(k)
        if (present(to)) then
            if (to%pick(k) /= 0) m = to%pick(k)
        end if
    end function chosen

    ! A unit name alone (over 0) or with a target after it; idx 0 when
    ! name is neither
    pure subroutine unit_and_target(name, idx, over)
        character(*), intent(in) :: name
        integer, intent(out) :: idx, over
        over = 0
        idx = find_unit(name)
        if (idx == 0) call split_target(name, idx, over)
    end subroutine unit_and_target

    ! run = unit [→] target: the unit's table index and the target's metric
    ! index, both 0 unless the whole run is that. The target names cannot
    ! end a unit name, so the first split that works is the only one.
    pure subroutine split_target(run, idx, over)
        character(*), intent(in) :: run
        integer, intent(out) :: idx, over
        integer :: k, a
        idx = 0
        over = 0
        a = index(run, arrow)
        if (a > 0) then
            idx  = find_unit(run(1:a-1))
            over = find_metric(run(a+len(arrow):))
        else
            splits: do k = 1, len(run) - 1
                idx  = find_unit(run(1:k))
                over = find_metric(run(k+1:))
                if (idx /= 0 .and. over /= 0) exit splits
            end do splits
        end if
        if (idx == 0 .or. over == 0) then
            idx = 0
            over = 0
        end if
    end subroutine split_target

    ! Index of name in the metric table, 0 when absent (case-sensitive)
    pure function find_metric(name) result(m)
        character(*), intent(in) :: name
        integer :: m
        m = 0
        if (len(name) == 0 .or. len(name) > len(metric(1)%name)) return
        m = findloc(metric%name, name, dim=1)
    end function find_metric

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
