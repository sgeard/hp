! Part of the calculator (calc_state): statistics: the data, the running
! total, the results and their table.
submodule (calc_state) calc_stats_sm
    use hp_maths, only: r_cov, r_decimal_clean
    implicit none

contains

    ! The results of a list just closed, kept by name. A line typed at the
    ! prompt shows them at once; in an expression the table waits to see
    ! whether anything follows the list, and is shown only if nothing does
    ! (apply_command, report_after_arg).
    module subroutine calculate_stats
        if (n_seq == 0) then
            write(6,'(a)') 'empty set { } -- no statistics'
            return
        end if

        call compute_stats()
        if (interactive) then
            call print_stats()
        else
            stats_pending = .true.
        end if
    end subroutine calculate_stats

    ! A token met while a list is open. `taken` is false for '=' and 'q',
    ! which are still obeyed: the list is given up (as an open matrix is),
    ! since nothing else could end the session. `known` is false for what
    ! cannot be a value of the list.
    module subroutine list_token(command, taken, known)
        character(*), intent(in) :: command
        logical, intent(out)     :: taken, known
        real(8) :: x, y
        integer :: idx

        taken = .true.
        known = .true.
        select case (command)
        case ('=', 'q', 'quit')
            call report_error(command//' ??? list not closed')
            complex_mode = tmp_cmode
            call clear_data()
            in_sequence = 0
            taken = .false.
            return
        end select
        if (n_seq == 0 .and. command == '{') then
            ! How a matrix used to be entered: say so and pass it over
            call report_error('{ ??? a matrix is entered as [ [1 2] [3 4] ]')
            complex_mode = tmp_cmode
            mat_entry    = .true.
            mat_skip     = 2
            return
        end if
        if (n_seq == 0) then
            call stats%clear()
            stats_stale = .false.
        end if
        if (command == '}') then
            in_sequence = 2
            complex_mode = tmp_cmode
            call calculate_stats
            return
        end if

        ! All elements must be the same so either all x or all x,y
        ! (x;y in comma mode)
        idx = index(command, value_separator())
        if (n_seq == 0) seq_is_x = (idx == 0)
        known = .false.
        if (seq_is_x .neqv. (idx == 0)) return
        if (seq_is_x) then
            if (.not. list_number(command, x)) return
        else
            ! a pair is exactly  x,y  -- reject a second separator or a missing half
            if (index(command(idx+1:), value_separator()) /= 0) return
            if (.not. list_number(command(1:idx-1), x)) return
            if (.not. list_number(command(idx+1:), y)) return
        end if
        known = .true.
        call append_value(x_seq, n_seq, x)
        if (.not. seq_is_x) call append_value(y_seq, n_seq, y)
        n_seq = n_seq + 1
        if (verbosity > 0) print *, x_seq(1:n_seq)
    end subroutine list_token

    ! A number of a list: inf and nan are numbers to read_number, but data
    ! with one have no statistics
    function list_number(text, x) result(ok)
        character(*), intent(in) :: text
        real(8), intent(inout)   :: x
        logical :: ok
        real(8) :: v
        ok = read_number(text, v)
        if (ok) ok = abs(v) <= huge(v)
        if (ok) x = v
    end function list_number

    ! The results are worked out when one is wanted, not as each value
    ! joins the data (S): a long total would otherwise sort its data
    ! afresh for every value
    module subroutine need_stats()
        if (.not. stats_stale) return
        call stats%clear()
        stats_stale = .false.
        ! No data, no results: compute_stats would read arrays that are not there
        if (n_seq == 0) return
        call compute_stats()
    end subroutine need_stats

    ! The result called `name`: false when the data give none of that
    ! name. Only a name that a result can have brings the results up to
    ! date: every number typed comes this way.
    module function stat_value(name, v) result(found)
        character(*), intent(in) :: name
        real(8), intent(out)     :: v
        logical :: found
        character(*), parameter :: NAMES = ' n ux px sx sumx sumx2 minx lqx mx uqx maxx' // &
            ' uy py sy sumy sumy2 miny lqy my uqy maxy sumxy cov a b corr r2 '
        v = 0
        found = index(NAMES, ' '//name//' ') > 0
        if (.not. found) return
        call need_stats()
        found = stats%contains(name)
        if (found) v = stats%get_value(name)
    end function stat_value

    ! Every result of the data, by name
    subroutine compute_stats()
        real(8) :: sxx, syy, sxy, a
        integer :: n

        n = n_seq
        stats_stale = .false.
        call stats%set('n', real(n,8))
        call column_stats(x_seq(1:n), 'x')
        pairs: block
            if (seq_is_x) exit pairs
            call column_stats(y_seq(1:n), 'y')
            call stats%set('sumxy', sum(x_seq(1:n)*y_seq(1:n)))
            if (n < 2) exit pairs
            sxx = r_cov(x_seq(1:n), x_seq(1:n))
            syy = r_cov(y_seq(1:n), y_seq(1:n))
            sxy = r_cov(x_seq(1:n), y_seq(1:n))
            ! The estimate, as sx and sy are: divided by n - 1
            call stats%set('cov', sxy*n/(n - 1))
            ! A vertical line has no gradient
            if (sxx == 0) exit pairs
            a = sxy/sxx
            call stats%set('a', a)
            call stats%set('b', stats%get_value('uy') - a*stats%get_value('ux'))
            ! A constant y fits (a = 0) but correlates with nothing
            if (syy == 0) exit pairs
            call stats%set('corr', sxy/sqrt(sxx*syy))
            call stats%set('r2', sxy**2/(sxx*syy))
        end block pairs
    end subroutine compute_stats

    ! 'S' (or Σ): x joins the data of the statistics and leaves the stack,
    ! so a list can be totalled a value at a time. When the data are points
    ! it is the point x, y that joins them.
    module subroutine add_to_data(command)
        character(*), intent(in) :: command
        type(rpn_t) :: xs, ys
        complex(8)  :: zx, zy
        logical     :: points

        points = n_seq > 0 .and. .not. seq_is_x
        if (.not. require_operands(merge(2, 1, points), command)) return
        xs = stack%peek(1)
        if (points) then
            ys = stack%peek(2)
        else
            ys = rpn_t()
        end if
        if (.not. xs%is_real() .or. .not. ys%is_real()) then
            call report_error(command//' ??? needs '//merge('real numbers ', 'a real number', points))
            return
        end if
        zx = xs%get_value()
        zy = ys%get_value()
        ! In finance mode what joins the total is a whole number of display units
        if (fin_mode) then
            zx = tidied(zx, get_places())
            zy = tidied(zy, get_places())
        end if
        if (n_seq == 0) then
            seq_is_x = .true.
            if (allocated(x_seq)) deallocate(x_seq)
            if (allocated(y_seq)) deallocate(y_seq)
        end if
        call append_value(x_seq, n_seq, zx%re)
        if (points) call append_value(y_seq, n_seq, zy%re)
        n_seq = n_seq + 1
        xs = stack%pop()
        if (points) ys = stack%pop()
        stats_stale = .true.

        if (interactive) call print_total()
    end subroutine add_to_data

    ! The count and the running total, as S and undo show them. The sums
    ! are taken here: the other results are not needed for them.
    module subroutine print_total()
        character(len=:), allocatable :: line, text
        character(len=12) :: count
        write(count,'(i0)') n_seq
        line = 'n = '//trim(count)
        if (n_seq > 0) then
            text = shown(column_sum(x_seq(1:n_seq)))
            line = line//'  sumx = '//text
            if (.not. seq_is_x) then
                text = shown(column_sum(y_seq(1:n_seq)))
                line = line//'  sumy = '//text
            end if
        end if
        write(6,'(a)') line
    end subroutine print_total

    ! The sum of a column; in finance mode without its binary residue
    function column_sum(v) result(s)
        real(8), intent(in) :: v(:)
        real(8) :: s
        s = sum(v)
        if (fin_mode) s = r_decimal_clean(s)
    end function column_sum

    ! v becomes value n + 1 of a, which holds n
    pure subroutine append_value(a, n, v)
        real(8), allocatable, intent(inout) :: a(:)
        integer, intent(in) :: n
        real(8), intent(in) :: v
        if (allocated(a)) then
            a = [a(1:n), v]
        else
            a = [v]
        end if
    end subroutine append_value

    ! 'cls': no data and no results
    module subroutine clear_data()
        stats_stale = .false.
        n_seq    = 0
        seq_is_x = .true.
        if (allocated(x_seq)) deallocate(x_seq)
        if (allocated(y_seq)) deallocate(y_seq)
        call stats%clear()
    end subroutine clear_data

    ! The results for one column of a list; c is 'x' or 'y' and ends, or
    ! sits inside, each name
    subroutine column_stats(v, c)
        real(8), intent(in)      :: v(:)
        character(1), intent(in) :: c
        real(8) :: mean, median, stddev, lower_q, upper_q
        integer :: n

        n = size(v)
        call summary_stats(v, mean, median, stddev, lower_q, upper_q)
        ! The same value throughout: its mean is that value and it has no
        ! spread, where the sums would leave a rounding residue for both
        if (minval(v) == maxval(v)) then
            mean   = v(1)
            stddev = 0
        end if
        call stats%set('u'//c, mean)
        call stats%set('p'//c, stddev)
        ! One value has no estimate of its spread
        if (n > 1) call stats%set('s'//c, stddev*sqrt(real(n,8)/(n - 1)))
        call stats%set('sum'//c, column_sum(v))
        call stats%set('sum'//c//'2', sum(v**2))
        call stats%set('min'//c, minval(v))
        call stats%set('lq'//c, lower_q)
        call stats%set('m'//c, median)
        call stats%set('uq'//c, upper_q)
        call stats%set('max'//c, maxval(v))
    end subroutine column_stats

    ! A result as it is shown, or '-' if the list did not give one
    function stat_text(name) result(text)
        character(*), intent(in) :: name
        character(len=:), allocatable :: text
        call need_stats()
        if (stats%contains(name)) then
            text = shown(stats%get_value(name))
        else
            text = '-'
        end if
    end function stat_text

    ! A value of the data as it is shown. Sums of very large values pass
    ! the top of the range: such a result is no number, and is refused by
    ! name (apply_calc), so it is not shown as one
    function shown(v) result(text)
        real(8), intent(in) :: v
        character(len=:), allocatable :: text
        if (abs(v) <= huge(v)) then
            call to_string(v, text)
        else
            text = 'overflow'
        end if
    end function shown

    ! The table of results: a row for each, the names to type beside what
    ! they are, and the values in a column for x and one for y. Under it,
    ! for a list of points, the line fitted to them.
    module subroutine print_stats()
        integer, parameter :: NROWS = 10, NFIT = 6
        character(len=8), parameter :: what(NROWS) = [character(len=8) :: &
            'mean', 's.d.', 'pop s.d.', 'sum', 'sum sq', 'min', 'lower q', 'median', 'upper q', 'max']
        character(len=3), parameter :: pre(NROWS) = [character(len=3) :: &
            'u', 's', 'p', 'sum', 'sum', 'min', 'lq', 'm', 'uq', 'max']
        character(len=1), parameter :: suf(NROWS) = [character(len=1) :: &
            '', '', '', '', '2', '', '', '', '', '']
        character(len=5), parameter :: fit(NFIT) = [character(len=5) :: &
            'a', 'b', 'corr', 'r2', 'cov', 'sumxy']
        character(len=40) :: xs(NROWS), ys(NROWS), fs(NFIT)
        character(len=12) :: count
        character(len=:), allocatable :: names, head, line
        integer :: i, w, nw
        logical :: two

        call need_stats()
        two = .not. seq_is_x
        nw  = merge(11, 5, two)
        ys  = ''
        do i = 1, NROWS
            xs(i) = stat_text(trim(pre(i))//'x'//trim(suf(i)))
            if (two) ys(i) = stat_text(trim(pre(i))//'y'//trim(suf(i)))
        end do
        w = max(maxval(len_trim(xs)), maxval(len_trim(ys)))

        write(count,'(i0)') n_seq
        head = ' n = '//trim(count)
        head = head//repeat(' ', max(1, 11 + nw - len(head)))//right('x', w + 2)
        if (two) head = head//right('y', w + 2)
        write(6,'(a)') head
        do i = 1, NROWS
            names = trim(pre(i))//'x'//trim(suf(i))
            if (two) names = names//' '//trim(pre(i))//'y'//trim(suf(i))
            line = ' '//what(i)//'  '//right(names, nw)//right(trim(xs(i)), w + 2)
            if (two) line = line//right(trim(ys(i)), w + 2)
            write(6,'(a)') line
        end do
        if (.not. two) return

        write(6,'(a)') ''
        if (stats%contains('a')) then
            write(6,'(a)') ' y = a x + b'
        else if (n_seq < 2) then
            write(6,'(a)') ' no line: needs at least 2 points'
        else
            write(6,'(a)') ' no line: x is constant'
        end if
        do i = 1, NFIT
            fs(i) = stat_text(trim(fit(i)))
        end do
        w = maxval(len_trim(fs))
        do i = 1, NFIT
            if (stats%contains(trim(fit(i)))) then
                write(6,'(a)') ' '//fit(i)//right(trim(fs(i)), w + 2)
            else if (fit(i) == 'corr' .and. stats%contains('a')) then
                write(6,'(a)') ' '//fit(i)//'  undefined, y is constant'
            end if
        end do
    end subroutine print_stats

    ! Text set to the right of a field
    pure function right(text, width) result(field)
        character(*), intent(in) :: text
        integer, intent(in)      :: width
        character(len=:), allocatable :: field
        field = repeat(' ', max(0, width - len(text)))//text
    end function right

    subroutine summary_stats(a, mean, median, stddev, lower_q, upper_q)
        real(8), intent(in)  :: a(:)
        real(8), intent(out) :: mean, median, stddev, lower_q, upper_q
        real(8) :: b(size(a))
        integer :: m, n
        n = size(a)
        b = a
        mean = sum(b)/n
        stddev = sqrt(r_cov(b, b))
        call sort(b)
        median = calc_median(b, m)
        if (n < 3) then
            lower_q = median
            upper_q = median
        else
            lower_q = calc_median(b(1:m))
            if (mod(n,2) == 0) then
                upper_q = calc_median(b(m+1:n))
            else
                upper_q = calc_median(b(m:n))
            end if
        end if
    end subroutine summary_stats

    function calc_median(a, mid) result(r)
        real(8), intent(in)  :: a(:)
        integer, intent(out), optional :: mid
        real(8) :: r
        integer :: m, n
        n = size(a)
        m = n/2
        if (mod(n,2) == 0) then
            ! halved first: the sum of two values near the top of the range overflows
            r = a(m)/2.0d0 + a(m+1)/2.0d0
        else
            m = m + 1
            r = a(m)
        end if
        if (present(mid)) then
            mid = m
        end if
    end function calc_median

    ! A merge sort: a long total (100,000 values of S) is sorted each time
    ! a result is wanted of it
    pure recursive subroutine sort(a)
        real(8), intent(inout) :: a(:)
        real(8), allocatable :: low(:), high(:)
        integer :: i, j, k

        if (size(a) < 2) return
        low  = a(1:size(a)/2)
        high = a(size(a)/2+1:)
        call sort(low)
        call sort(high)
        i = 1
        j = 1
        do k = 1, size(a)
            if (j > size(high)) then
                a(k) = low(i)
                i = i + 1
            else if (i > size(low)) then
                a(k) = high(j)
                j = j + 1
            else if (low(i) <= high(j)) then
                a(k) = low(i)
                i = i + 1
            else
                a(k) = high(j)
                j = j + 1
            end if
        end do
    end subroutine sort

end submodule calc_stats_sm
