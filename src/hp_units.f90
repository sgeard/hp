! Imperial -> metric conversion for the HP calculator (pure, no state).
!
! A small fixed set of imperial units converts to a metric target unit, one
! per kind: length mm cm m km (default m), mass g kg (kg), volume (UK
! imperial) mL L (L), area ha, temperature °C. A unit_targets_t holds the
! choice; a target written after the imperial unit overrides it once
! ("9.4"cm", "9.4"→cm", "72 incm"). The stack holds bare numbers; no unit
! is tracked.
!
! Two ways in, with identical results:
!   parse_quantity  a token of number+unit pairs ("5'11"", "7st5lb", "98.6°F")
!   convert_unit    a bare unit name applied to a value ("72 in")
!
! The unit table (hp_units_sm) is the single source of truth for unit names;
! callers ask is_unit / unit_names rather than repeating the list.
! Like hp_maths this module has no I/O, no state and no hp dependency.
!
! It also owns the number grammar (is_real_literal), because a quantity's
! numbers and the calculator's plain numbers must agree on what a number is.
! The decimal mark is always passed in: this module does not know the mode.
module hp_units
    use iso_fortran_env, only: real64
    implicit none
    private

    public :: quantity_t, unit_targets_t
    public :: Q_OK, Q_NOT_QUANTITY, Q_UNKNOWN_UNIT, Q_MIXED_UNITS, Q_REPEATED_UNIT
    public :: parse_quantity, is_unit, convert_unit, convert_unit_c, unit_names
    public :: is_real_literal, metric_names

    !! Outcome of a parse or conversion
    integer, parameter :: Q_OK            = 0  !! value and label are valid
    integer, parameter :: Q_NOT_QUANTITY  = 1  !! not a quantity: let the caller try other readings
    integer, parameter :: Q_UNKNOWN_UNIT  = 2  !! a later pair names no unit in the table
    integer, parameter :: Q_MIXED_UNITS   = 3  !! pairs of different kinds (incl. temperature in a composite)
    integer, parameter :: Q_REPEATED_UNIT = 4  !! one unit (after alias resolution) twice

    !! A converted quantity: the metric value and which metric unit it is in
    type quantity_t
        integer               :: status = Q_NOT_QUANTITY
        real(real64)          :: value  = 0   !! metric value, valid when status == Q_OK
        integer, private      :: ukind  = 0   !! kind of quantity (0 = none)
        integer, private      :: target = 0   !! the metric unit value is in (0 = none)
    contains
        procedure :: ok     => ok_quantity
        procedure :: label  => label_quantity
        procedure :: reason => reason_quantity
    end type quantity_t

    !! The metric unit each kind converts to. Default: m kg L ha °C
    type unit_targets_t
        integer, private :: pick(5) = 0   !! per kind; 0 = the default
    contains
        procedure :: set   => set_target
        procedure :: names => target_names
    end type unit_targets_t

    interface
        !! status == Q_OK
        pure module function ok_quantity(this) result(r)
            class(quantity_t), intent(in) :: this
            logical :: r
        end function ok_quantity

        !! Target-unit label, e.g. 'mm', 'kg', 'L', 'ha', '°C'; '' unless OK
        pure module function label_quantity(this) result(r)
            class(quantity_t), intent(in) :: this
            character(len=:), allocatable :: r
        end function label_quantity

        !! Text for the '???' line; '' for Q_OK and Q_NOT_QUANTITY
        pure module function reason_quantity(this) result(r)
            class(quantity_t), intent(in) :: this
            character(len=:), allocatable :: r
        end function reason_quantity

        !! Make `name` (mm cm m km g kg mL ml L l ha °C) the target for its
        !! kind; ok false (and nothing changed) for any other name
        pure module subroutine set_target(this, name, ok)
            class(unit_targets_t), intent(inout) :: this
            character(*), intent(in) :: name
            logical, intent(out) :: ok
        end subroutine set_target

        !! The length, mass and volume targets, e.g. 'mm kg L'
        pure module function target_names(this) result(r)
            class(unit_targets_t), intent(in) :: this
            character(len=:), allocatable :: r
        end function target_names

        !! Literal form: [sign] number unit { number unit } [ [→] target ].
        !! mark is the decimal mark, '.' (default) or ','; to the targets
        !! (default m kg L ha °C)
        pure module function parse_quantity(token, mark, to) result(q)
            character(*), intent(in) :: token
            character(1), intent(in), optional :: mark
            type(unit_targets_t), intent(in), optional :: to
            type(quantity_t) :: q
        end function parse_quantity

        !! True when text is a plain real literal with decimal mark `mark`:
        !!   [sign] ( mantissa [ (e|E|d|D) [sign] digits ] | inf | nan )
        !! It shares the mantissa rule with the quantity parser, and is what
        !! the calculator checks before a list-directed read, which would
        !! otherwise accept 1/2, 2*3, 1+2 and null values silently.
        pure module function is_real_literal(text, mark) result(r)
            character(*), intent(in) :: text
            character(1), intent(in) :: mark
            logical :: r
        end function is_real_literal

        !! True when name is a unit name (or alias) in the table, alone or
        !! followed by a target: 'in', 'incm', 'in→cm'
        pure module function is_unit(name) result(r)
            character(*), intent(in) :: name
            logical :: r
        end function is_unit

        !! Command form, real value: x in unit `name` (as is_unit) -> metric
        !! quantity in the target for its kind
        pure module function convert_unit(name, x, to) result(q)
            character(*), intent(in) :: name
            real(real64), intent(in) :: x
            type(unit_targets_t), intent(in), optional :: to
            type(quantity_t) :: q
        end function convert_unit

        !! Command form, complex value (cartesian); z unchanged for an unknown
        !! name or a target of the wrong kind
        pure module function convert_unit_c(name, z, to) result(w)
            character(*), intent(in)    :: name
            complex(real64), intent(in) :: z
            type(unit_targets_t), intent(in), optional :: to
            complex(real64) :: w
        end function convert_unit_c

        !! Every unit name in table order, space separated (for help)
        pure module function unit_names() result(r)
            character(len=:), allocatable :: r
        end function unit_names

        !! Every metric target name, space separated (for help)
        pure module function metric_names() result(r)
            character(len=:), allocatable :: r
        end function metric_names
    end interface

end module hp_units
