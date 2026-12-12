! Implementation of the unit conversions.
!
! The table below is the single source of truth for unit names. Each entry
! carries the canonical unit id (aliases share one), the kind, whether it is
! metric, and the affine map to the kind's base unit (m kg L ha °C rad):
!     base = (value + offset) * factor        value = base / factor - offset
! The offset is non-zero only for °F. A conversion is source -> base ->
! result, so any unit can be the source and any unit of the same kind the
! result. Only a metric unit can be a session target (unit_targets_t), and
! only an imperial name is a command alone (g and m mean other things to
! hp, deg and rad set its angle mode): a metric or angle source needs a
! number in front or an arrow after ("180cm", "m→ft", "deg→rad").
! Temperatures are never combined: the offset is applied to one pair only.
!
! Angles are a kind like the others, except that the result unit when none
! is written is the caller's angle mode (unit_targets_t%set_angle), and
! that ' " and '' are names of two kinds: feet and inches unless the
! quantity is already an angle, or its result unit is one ("12deg30'15''",
! "30'→rad").
!
! The parser works on bytes: '°' (UTF-8 C2 B0) is neither a digit nor '.',
! so '°F' falls inside a unit run with no special handling.
submodule (hp_units) hp_units_sm
    implicit none

    ! Kinds, doubling as indices into unit_targets_t%pick
    integer, parameter :: K_LENGTH = 1, K_MASS = 2, K_VOLUME = 3, K_AREA = 4, K_TEMP = 5, K_ANGLE = 6

    !! 'unit → result' may be written with either arrow
    character(len=*), parameter :: arrow = '→'        !! 3 bytes in UTF-8
    character(len=*), parameter :: ascii_arrow = '->'

    type unit_def_t
        character(len=4) :: name    !! as typed; '°F' is 3 bytes in UTF-8
        integer          :: id      !! canonical unit: aliases share an id
        integer          :: kind
        real(real64)     :: factor
        real(real64)     :: offset
        logical          :: metric
    end type unit_def_t

    integer, parameter :: N_IDS = 26
    real(real64), parameter :: pi = 4*atan(1.0d0)

    ! Positional constructors only (ifx swaps character components given by keyword).
    ! Factors are exact by definition. Imperial first, then metric, then angles.
    type(unit_def_t), parameter :: table(*) = [                                     &
        unit_def_t('in',    1, K_LENGTH, 0.0254d0,          0.0d0, .false.),       &
        unit_def_t('"',     1, K_LENGTH, 0.0254d0,          0.0d0, .false.),       &
        unit_def_t("''",    1, K_LENGTH, 0.0254d0,          0.0d0, .false.),       &
        unit_def_t('ft',    2, K_LENGTH, 0.3048d0,          0.0d0, .false.),       &
        unit_def_t("'",     2, K_LENGTH, 0.3048d0,          0.0d0, .false.),       &
        unit_def_t('yd',    3, K_LENGTH, 0.9144d0,          0.0d0, .false.),       &
        unit_def_t('mi',    4, K_LENGTH, 1609.344d0,        0.0d0, .false.),       &
        unit_def_t('oz',    5, K_MASS,   0.028349523125d0,  0.0d0, .false.),       &
        unit_def_t('lb',    6, K_MASS,   0.45359237d0,      0.0d0, .false.),       &
        unit_def_t('st',    7, K_MASS,   6.35029318d0,      0.0d0, .false.),       &
        unit_def_t('floz',  8, K_VOLUME, 0.0284130625d0,    0.0d0, .false.),       &
        unit_def_t('pt',    9, K_VOLUME, 0.56826125d0,      0.0d0, .false.),       &
        unit_def_t('gal',  10, K_VOLUME, 4.54609d0,         0.0d0, .false.),       &
        unit_def_t('acre', 11, K_AREA,   0.40468564224d0,   0.0d0, .false.),       &
        unit_def_t('degF', 12, K_TEMP,   5.0d0/9.0d0,     -32.0d0, .false.),       &
        unit_def_t('°F',   12, K_TEMP,   5.0d0/9.0d0,     -32.0d0, .false.),       &
        unit_def_t('mm',   13, K_LENGTH, 1.0d-3,            0.0d0, .true.),        &
        unit_def_t('cm',   14, K_LENGTH, 1.0d-2,            0.0d0, .true.),        &
        unit_def_t('m',    15, K_LENGTH, 1.0d0,             0.0d0, .true.),        &
        unit_def_t('km',   16, K_LENGTH, 1.0d3,             0.0d0, .true.),        &
        unit_def_t('g',    17, K_MASS,   1.0d-3,            0.0d0, .true.),        &
        unit_def_t('kg',   18, K_MASS,   1.0d0,             0.0d0, .true.),        &
        unit_def_t('mL',   19, K_VOLUME, 1.0d-3,            0.0d0, .true.),        &
        unit_def_t('ml',   19, K_VOLUME, 1.0d-3,            0.0d0, .true.),        &
        unit_def_t('L',    20, K_VOLUME, 1.0d0,             0.0d0, .true.),        &
        unit_def_t('l',    20, K_VOLUME, 1.0d0,             0.0d0, .true.),        &
        unit_def_t('ha',   21, K_AREA,   1.0d0,             0.0d0, .true.),        &
        unit_def_t('°C',   22, K_TEMP,   1.0d0,             0.0d0, .true.),        &
        unit_def_t('deg',  23, K_ANGLE,  pi/180,            0.0d0, .false.),       &
        unit_def_t('°',    23, K_ANGLE,  pi/180,            0.0d0, .false.),       &
        unit_def_t('rad',  24, K_ANGLE,  1.0d0,             0.0d0, .false.),       &
        unit_def_t("'",    25, K_ANGLE,  pi/10800,          0.0d0, .false.),       &
        unit_def_t('"',    26, K_ANGLE,  pi/648000,         0.0d0, .false.),       &
        unit_def_t("''",   26, K_ANGLE,  pi/648000,         0.0d0, .false.)        &
    ]
    integer, parameter :: IDX_DEG = 29, IDX_RAD = 31
    !! the default target per kind, as table indices: m kg L ha °C deg
    integer, parameter :: default_pick(6) = [19, 22, 25, 27, 28, IDX_DEG]

    character(len=*), parameter :: digits = '0123456789'
    integer, parameter :: MAX_NUMBER = 400   !! the longest run of digits read as a number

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
            r = trim(table(this%target)%name)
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
        m = find_unit(name)
        ok = m /= 0
        if (ok) ok = table(m)%metric
        if (ok) this%pick(table(m)%kind) = m
    end subroutine set_target

    pure module subroutine set_angle(this, degrees)
        class(unit_targets_t), intent(inout) :: this
        logical, intent(in) :: degrees
        this%pick(K_ANGLE) = merge(IDX_DEG, IDX_RAD, degrees)
    end subroutine set_angle

    pure module function target_names(this) result(r)
        class(unit_targets_t), intent(in) :: this
        character(len=:), allocatable :: r
        r = trim(table(chosen(K_LENGTH, this))%name)//' '// &
            trim(table(chosen(K_MASS, this))%name)//' '//   &
            trim(table(chosen(K_VOLUME, this))%name)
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
                idx = find_unit(rest(num_len+1:num_len+unit_len), q%ukind)
                over = 0
                if (idx == 0) then
                    call split_target(rest(num_len+1:num_len+unit_len), idx, over, .false., q%ukind)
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
                ! a temperature stands alone: its offset is applied once
                if (u%kind == K_TEMP .and. any(seen) .and. .not. seen(u%id)) then
                    q%status = Q_MIXED_UNITS
                    return
                end if
                if (seen(u%id)) then
                    q%status = Q_REPEATED_UNIT
                    return
                end if
                seen(u%id) = .true.
                if (over /= 0) then
                    if (table(over)%kind /= u%kind) then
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
                ! The sign applies to the whole quantity
                q%value = q%value + to_base(sgn*v, idx)

                pos = pos + num_len + unit_len
            end associate
        end do pairs

        ! A bare sign has no pair at all
        if (q%ukind /= 0) then
            if (q%target == 0) q%target = chosen(q%ukind, to)
            q%value = from_base(q%value, q%target)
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
            if (table(over)%kind /= q%ukind) then
                q%status = Q_MIXED_UNITS
                return
            end if
            q%target = over
        else
            q%target = chosen(q%ukind, to)
        end if
        q%value  = from_base(to_base(x, idx), q%target)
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
        if (table(m)%kind /= table(idx)%kind) return
        w = (z + table(idx)%offset)*table(idx)%factor/table(m)%factor - table(m)%offset
    end function convert_unit_c

    ! The names of the units picked out by a mask over the table
    pure function names_where(mask) result(r)
        logical, intent(in) :: mask(:)
        character(len=:), allocatable :: r
        integer :: i
        r = ''
        do i = 1, size(table)
            if (.not. mask(i)) cycle
            if (len(r) > 0) r = r//' '
            r = r//trim(table(i)%name)
        end do
    end function names_where

    pure module function unit_names() result(r)
        character(len=:), allocatable :: r
        integer :: i
        r = names_where([(alone(i), i = 1, size(table))])
    end function unit_names

    pure module function angle_names() result(r)
        character(len=:), allocatable :: r
        r = names_where(table%kind == K_ANGLE)
    end function angle_names

    pure module function metric_names() result(r)
        character(len=:), allocatable :: r
        r = names_where([table%metric])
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

    ! The command form: an imperial unit name alone (over 0), or a unit and
    ! the result unit after it; idx 0 when name is neither. A metric name
    ! alone is not a command.
    pure subroutine unit_and_target(name, idx, over)
        character(*), intent(in) :: name
        integer, intent(out) :: idx, over
        over = 0
        idx = find_unit(name)
        if (idx /= 0) then
            if (.not. alone(idx)) idx = 0
        else
            call split_target(name, idx, over, .true., 0)
        end if
    end subroutine unit_and_target

    ! run = unit [arrow] result: the table indices of both, 0 unless the
    ! whole run is that. Without an arrow the longest unit that leaves a
    ! result is taken ("mmm" is mm to m), and when bare (no number in front)
    ! the unit must be imperial: a metric or angle one needs the arrow.
    ! kind is the kind of the quantity so far, 0 when there is none.
    pure subroutine split_target(run, idx, over, bare, kind)
        character(*), intent(in) :: run
        integer, intent(out) :: idx, over
        logical, intent(in)  :: bare
        integer, intent(in)  :: kind
        integer :: k, a, alen
        logical :: found
        alen = len(arrow)
        a = index(run, arrow)
        if (a == 0) then
            alen = len(ascii_arrow)
            a = index(run, ascii_arrow)
        end if
        if (a > 0) then
            call unit_pair(run(1:a-1), run(a+alen:), kind, idx, over)
            found = idx /= 0 .and. over /= 0
        else
            found = .false.
            idx = 0
            over = 0
            splits: do k = len(run) - 1, 1, -1
                call unit_pair(run(1:k), run(k+1:), kind, idx, over)
                found = idx /= 0 .and. over /= 0
                if (found .and. bare) found = alone(idx)
                if (found) exit splits
            end do splits
        end if
        if (.not. found) then
            idx = 0
            over = 0
        end if
    end subroutine split_target

    ! The table indices of a unit and its result unit, 0 for a name that is
    ! not one. Each name is read as the kind already known where it can be:
    ! the result as the unit's kind, and (kind 0) the unit as the result's.
    pure subroutine unit_pair(src, dst, kind, idx, over)
        character(*), intent(in) :: src, dst
        integer, intent(in)  :: kind
        integer, intent(out) :: idx, over
        integer :: j
        over = 0
        idx = find_unit(src, kind)
        if (idx == 0) return
        over = find_unit(dst, table(idx)%kind)
        if (over == 0 .or. kind /= 0) return
        if (table(over)%kind == table(idx)%kind) return
        j = find_unit(src, table(over)%kind)
        if (table(j)%kind == table(over)%kind) idx = j
    end subroutine unit_pair

    ! True when unit idx is a command alone: an imperial unit
    pure function alone(idx) result(r)
        integer, intent(in) :: idx
        logical :: r
        r = .not. table(idx)%metric .and. table(idx)%kind /= K_ANGLE
    end function alone

    ! value in unit idx -> the kind's base unit
    elemental function to_base(value, idx) result(b)
        real(real64), intent(in) :: value
        integer, intent(in)      :: idx
        real(real64) :: b
        b = (value + table(idx)%offset)*table(idx)%factor
    end function to_base

    ! base value -> unit idx
    elemental function from_base(b, idx) result(value)
        real(real64), intent(in) :: b
        integer, intent(in)      :: idx
        real(real64) :: value
        value = b/table(idx)%factor - table(idx)%offset
    end function from_base

    ! Index of name in the table, 0 when absent: the entry of the given
    ! kind when there is one, else the first. Matching is whole-name and
    ! case-sensitive; '' and anything longer than a table name never match.
    pure function find_unit(name, kind) result(idx)
        character(*), intent(in) :: name
        integer, intent(in), optional :: kind
        integer :: idx
        idx = 0
        if (len(name) == 0 .or. len(name) > len(table(1)%name)) return
        if (present(kind)) idx = findloc(table%name == name .and. table%kind == kind, .true., dim=1)
        if (idx == 0) idx = findloc(table%name, name, dim=1)
    end function find_unit

    ! digits [ mark [digits] ] | mark digits : nothing but digits and the mark,
    ! at least one digit, at most one mark
    ! A number is never as long as
    ! MAX_NUMBER: beyond it the read of the text aborts under flang and
    ! aof (768 digits), whatever iostat is given.
    pure function is_number(s, mark) result(r)
        character(*), intent(in) :: s
        character(1), intent(in) :: mark
        logical :: r
        r = len(s) <= MAX_NUMBER
        if (r) r = verify(s, digits//mark) == 0 .and. scan(s, digits) > 0 .and. &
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
