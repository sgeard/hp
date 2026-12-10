! Part of the calculator (calc_state): calc_token, which takes one token of a
! calculation to the command it names.
submodule (calc_state) calc_token_sm
    use hp_units, only: quantity_t, Q_NOT_QUANTITY, parse_quantity, is_unit
    use hp_sys, only: input_waiting
    use hp_matrix, only: matrix_det, matrix_trace, matrix_norm
    implicit none

contains

    ! The calculator proper: one token applied to the stack and the modes
    module subroutine calc_token(command, ok)
        use, intrinsic :: ieee_arithmetic
        character(*), intent(in) :: command
        logical, intent(out)     :: ok

        real(8)                 :: r, im
        complex(8)              :: z
        real(8), allocatable    :: tmp_seq(:)
        complex(8), allocatable :: elems(:,:)
        type(rpn_t)             :: us, zs
        integer                 :: m, idx, i
        logical                 :: taken
        integer, parameter      :: mem_block_size = 10


        ! Whatever is not the calculator's leaves this block for the end
        calc: block
            ok = .true.
            if (len_trim(command) == 0) then
                return
            end if

            if (verbosity > 0) then
                write(*,'(a)') 'Applying: '//command
            end if

            ! 'to' / '→' takes the next token as the metric unit to convert to;
            ! before '=' or 'q' it is a bare 'to', and those still act
            if (pending_to) then
                select case (command)
                case ('=', 'q', 'quit')
                    call end_pending_to()
                case default
                    pending_to = .false.
                    call set_to(command)
                    return
                end select
            end if

            if (in_sequence == 1) then
                if (mat_entry) then
                    call matrix_token(command, taken)
                    if (taken) return
                end if
            end if
            if (in_sequence == 1) then
                if (n_seq == 0 .and. command == '{') then
                    ! How a matrix used to be entered: say so and pass it over
                    call report_error('{ ??? a matrix is entered as [ [1 2] [3 4] ]')
                    complex_mode = tmp_cmode
                    mat_entry    = .true.
                    mat_skip     = 2
                    return
                end if
                if (n_seq == 0) call stats%clear()
                if (command == '}') then
                    in_sequence = 2
                    complex_mode = tmp_cmode
                    call calculate_stats

                else
                    ! All elements must be the same so either all x or all x,y
                    ! (x;y in comma mode)
                    idx = index(command,value_separator())
                    if (n_seq == 0) then
                        seq_is_x = (idx == 0)
                    end if
                    if (seq_is_x .neqv. (idx == 0)) then
                        exit calc
                    end if
                    if (seq_is_x) then
                        if (.not. read_number(command, r)) exit calc
                        im = 0
                    else
                        ! a pair is exactly  x,y  -- reject a second separator or a missing half
                        if (index(command(idx+1:),value_separator()) /= 0) exit calc
                        if (.not. read_number(command(1:idx-1), r)) exit calc
                        if (.not. read_number(command(idx+1:), im)) exit calc
                    end if
                    ! Initial allocation
                    if (n_seq == 0 .and. .not. allocated(x_seq)) then
                        allocate(x_seq(mem_block_size))
                        if (.not. seq_is_x) then
                            allocate(y_seq(mem_block_size))
                        end if
                    end if

                    if (n_seq == size(x_seq)) then
                        ! Expand array
                        allocate(tmp_seq(n_seq + mem_block_size))
                        tmp_seq(1:n_seq) = x_seq
                        call move_alloc(tmp_seq, x_seq)
                        if (.not. seq_is_x) then
                            allocate(tmp_seq(n_seq + mem_block_size))
                            tmp_seq(1:n_seq) = y_seq
                            call move_alloc(tmp_seq, y_seq)
                       end if
                    end if
                    n_seq = n_seq + 1
                    x_seq(n_seq) = r
                    if (.not. seq_is_x) then
                        y_seq(n_seq) = im
                    end if
                    if (verbosity > 0) then
                        print *,x_seq(1:n_seq)
                    end if
                end if
                return
            end if

            select case(command)

            case('q','quit')
               ok = .false.
               return

            case('=')
               ok = .false.
               return

            case ('ss')
                call stack%print(.true.)

            case('{')
                ! Start sequence
                in_sequence = 1
                n_seq = 0
                ! Fresh arrays per sequence: an x-only sequence must not inherit a
                ! missing/short y_seq from an earlier pair sequence (or vice versa)
                if (allocated(x_seq)) deallocate(x_seq)
                if (allocated(y_seq)) deallocate(y_seq)
                tmp_cmode = complex_mode
                complex_mode = .false.

            case('[')
                call matrix_begin()

            case('--')
                if (matrix_unary('-', command)) return
                call invoke_unary(chs_fr, command)

            case('^','↑')
                if (.not. require_operands(1, command, matrix_ok=.true.)) return
                call stack%push(stack%peek(1))

            case('T')
                if (.not. require_matrix(command)) return
                zs = stack%peek(1)
                call zs%set_matrix(transpose(zs%get_matrix()))
                call stack%set(zs)

            case('dim')
                if (.not. require_matrix(command)) return
                zs = stack%peek(1)
                call stack%push(cmplx(zs%rows(), 0, 8))
                call stack%push(cmplx(zs%cols(), 0, 8))

            case('get')
                ! A row col get: the element in x, the matrix kept in y
                if (.not. require_operands(3, command, matrix_ok=.true.)) return
                zs = stack%peek(3)
                if (.not. zs%is_matrix()) then
                    call report_error(command//' ??? needs a matrix')
                    return
                end if
                if (.not. element_index(stack%peek(2), zs%rows(), command, m)) return
                if (.not. element_index(stack%peek(1), zs%cols(), command, idx)) return
                elems = zs%get_matrix()
                us = stack%pop()
                us = stack%pop()
                call stack%push(elems(m, idx))

            case('put')
                ! A value row col put: the matrix with that element changed
                if (.not. require_operands(4, command, matrix_ok=.true.)) return
                zs = stack%peek(4)
                if (.not. zs%is_matrix()) then
                    call report_error(command//' ??? needs a matrix')
                    return
                end if
                us = stack%peek(3)
                if (us%is_matrix()) then
                    call report_error(command//' ??? not for a matrix')
                    return
                end if
                if (.not. element_index(stack%peek(2), zs%rows(), command, m)) return
                if (.not. element_index(stack%peek(1), zs%cols(), command, idx)) return
                elems = zs%get_matrix()
                elems(m, idx) = cartesian_value(us)
                call zs%set_matrix(elems)
                us = stack%pop()
                us = stack%pop()
                us = stack%pop()
                call stack%set(zs)

            case('det', 'tr')
                if (.not. require_matrix(command)) return
                zs = stack%peek(1)
                if (zs%rows() /= zs%cols()) then
                    call report_error(command//' ??? needs a square matrix')
                    return
                end if
                if (command == 'det') then
                    z = matrix_det(zs%get_matrix())
                else
                    z = matrix_trace(zs%get_matrix())
                end if
                zs = stack%pop()
                call stack%push(z)

            case('norm')
                if (.not. require_matrix(command)) return
                zs = stack%pop()
                call stack%push(cmplx(matrix_norm(zs%get_matrix()), 0, 8))

            case('sv', 'svd', 'rank', 'nullity', 'null', 'cond', 'pinv')
                call singular_values(command)

            case('ev', 'eig')
                call eigen_values(command)

            case('idn')
                if (.not. require_operands(1, command)) return
                if (.not. matrix_size(stack%peek(1), command, m)) return
                call zs%set_matrix(identity(m))
                call stack%set(zs)

            case('zero')
                if (.not. require_operands(2, command)) return
                if (.not. matrix_size(stack%peek(2), command, m)) return
                if (.not. matrix_size(stack%peek(1), command, idx)) return
                zs = stack%pop()
                call zs%set_matrix(reshape([(cmplx(0, 0, 8), i = 1, m*idx)], [m, idx]))
                call stack%set(zs)

            case('+')
                if (.not. matrix_binary('+', command)) call invoke_binary(add_fr, command)
                call fin_tidy_x()

            case('-','−')
                if (.not. matrix_binary('-', command)) call invoke_binary(subtract_fr, command)
                call fin_tidy_x()

            case('*','×')
                if (.not. matrix_binary('*', command)) call invoke_binary(multiply_fr, command)
                call fin_tidy_x()

            case('/','÷','∕')
                if (.not. matrix_binary('/', command)) then
                    if (.not. require_operands(2, command)) return
                    if (divisor_is_zero(command)) return
                    call invoke_binary(divide_fr, command)
                end if
                call fin_tidy_x()

            case('^x')
                if (matrix_binary('^', command)) return
                call invoke_binary(power_fr, command)

            case('^/x')
                if (matrix_binary('r', command)) return
                ! Only raising to a real power is supported
                zs = stack%peek(1)
                if (zs%is_real()) then
                    call invoke_binary(root_fr, command)
                else
                    exit calc
                end if

            case('>')
                call invoke_unary(next_root_fr, command)

            case('<')
                call invoke_unary(previous_root_fr, command)

            case('%')
                call invoke_binary(percent_fr, command)
                ! In finance mode a percentage is an amount
                if (fin_mode .and. .not. err_flag) call tidy(1, get_places())

            case('xy','XY')
               if (.not. require_operands(2, command, matrix_ok=.true.)) return
               call stack%swap

            case('R')
               call stack%rotate_down

            case('r')
               call stack%rotate_up

            case('CLA','cla')
                call stack%clear
                mem = rpn_t()
                flags = .false.
                call clear_data()

            case('CL','cl')
                call stack%clear


            case('CLX','clx')
               call stack%set(rpn_t())

            case('_')
                if (matrix_unary('_', command)) return
                call invoke_unary(conj_fr, command)

            case('†','H')
                ! The Hermitian conjugate; of a number, its conjugate
                if (matrix_unary('H', command)) return
                call invoke_unary(conj_fr, command)

            case('len','||')
                if (complex_mode) then
                    call invoke_unary(len_fr, command)
                    ! Length is always reported as (x,0) and marked is_cartesian
                    zs = stack%peek(1)
                    call zs%set_value(is_cartesian=.true.)
                    call stack%set(zs,1)
                else
                    call invoke_binary(hypot_fr, command)
                end if

            case('split')
                call apply_split(command)

            case('rnd')
                ! x becomes what the decimal places show of it
                if (.not. require_operands(1, command, matrix_ok=.true.)) return
                call tidy(1, get_places())

            case('abs','re','im','arg','int','rem','nint','floor','ceil')
                call apply_whole(command)

            case('mod')
                call apply_mod(command)

            case('drop')
               if (.not. require_operands(1, command, matrix_ok=.true.)) return
               zs = stack%pop()

            case('ri')
               ! Swap real and imaginary parts
                call invoke_unary(swap_real_imaginary_fr, command)

            case('to_pol')
                ! Convert x + iy to r + i theta
                if (.not. require_operands(1, command)) return
                zs = stack%peek(1)
                call stack%set(to_polar(zs))

            case('to_cart')
                ! Convert (r,theta) to (x,y)
                if (.not. require_operands(1, command)) return
                zs = stack%peek(1)
                call stack%set(to_cartesian(zs))

            case('1/')
                if (matrix_unary('/', command)) return
                if (.not. require_operands(1, command)) return
                if (divisor_is_zero(command)) return
                call invoke_unary(reciprocal_fr, command)

            case('^2','sq')
                call invoke_unary(power_2_fr, command)

            case('^/2','sqrt','√')
                call invoke_unary(sqrt_fr, command)

            case('^3','cb')
                call invoke_unary(power_3_fr, command)

            case('^/3','cbrt')
                call invoke_unary(cbrt_fr, command)

            case('^*2','alog2')
                call invoke_unary(exp_2_fr, command)

            case('^*10','alog10','alog')
                call invoke_unary(exp_10_fr, command)

            case('exp')
                call invoke_unary(exp_e_fr, command)

            case('ln')
                call invoke_unary(ln_fr, command)

            case('log2')
                call invoke_unary(log2_fr, command)

            case('log10','log')
                call invoke_unary(lg_fr, command)

            case('sinh')
                call invoke_unary(hsine_fr, command)

            case('cosh')
                call invoke_unary(hcosine_fr, command)

            case('tanh')
                call invoke_unary(htangent_fr, command)

            case('sin')
                call invoke_unary(sine_fr, command)

            case('cos')
                call invoke_unary(cosine_fr, command)

            case('tan')
                call invoke_unary(tangent_fr, command)

            case('asin')
                call invoke_unary(asine_fr, command)

            case('asinh')
                call invoke_unary(ahsine_fr, command)

            case('acos')
                call invoke_unary(acosine_fr, command)

            case('acosh')
                call invoke_unary(ahcosine_fr, command)

            case('atan')
                call invoke_unary(atangent_fr, command)

            case('atanh')
                call invoke_unary(ahtangent_fr, command)

            case('sec')
                call invoke_unary(secant_fr, command)

            case('csc','cosec')
                call invoke_unary(cosecant_fr, command)

            case('cot')
                call invoke_unary(cotangent_fr, command)

            case('sech')
                call invoke_unary(hsecant_fr, command)

            case('csch','cosech')
                call invoke_unary(hcosecant_fr, command)

            case('coth')
                call invoke_unary(hcotangent_fr, command)

            case('asec')
                call invoke_unary(asecant_fr, command)

            case('acsc','acosec')
                call invoke_unary(acosecant_fr, command)

            case('acot')
                call invoke_unary(acotangent_fr, command)

            case('asech')
                call invoke_unary(ahsecant_fr, command)

            case('acsch','acosech')
                call invoke_unary(ahcosecant_fr, command)

            case('acoth')
                call invoke_unary(ahcotangent_fr, command)

            case('atan2')
                ! the angle of a point: there is none for complex coordinates
                if (.not. require_operands(2, command)) return
                if (aimag(cartesian_value(stack%peek(1))) /= 0 .or. &
                    aimag(cartesian_value(stack%peek(2))) /= 0) then
                    call report_error(command//' ??? needs real numbers')
                    return
                end if
                call invoke_binary(atangent2_fr, command)

            case('gamma')
                call invoke_unary(gamma_fr, command)

            case('W')
                ! Can be two results so need to do something special have_expression
                block
                    real(8), allocatable :: r(:)
                    complex(8) :: cv
                    if (.not. require_operands(1, command)) return
                    zs = stack%peek(1)
                    cv = cartesian_value(zs)
                    if (cv%im /= 0) then
                        call report_error(command//' ??? needs a real number')
                        return
                    end if
                    call zs%set_value(cv, is_cartesian=.true.)
                    if (abs(cv%re + exp(-1.0d0)) < 1.0d-8) then
                        call zs%set_value(cmplx(-1.0d0,0,8))
                        call stack%set(zs,1)
                    else if (abs(cv%re) < 1.0d-9) then
                        call zs%set_value(cmplx(0.0d0,0,8))
                        call stack%set(zs,1)
                    else if (cv%re > -exp(-1.0d0)) then
                        r = w_fr(zs)
                        if (size(r) == 2) then
                            ! Second root to y via a real push so the stack
                            ! count includes it, first root replaces x
                            call zs%set_value(cmplx(r(2),0,8))
                            call stack%set(zs,1)
                            call zs%set_value(cmplx(r(1),0,8))
                            call stack%push(zs)
                        else
                            call zs%set_value(cmplx(r(1),0,8))
                            call stack%set(zs,1)
                        end if
                    else
                        call report_error(command//' ??? out of range, needs -1/e or more')
                    end if
                end block

            case('S','Σ')
                call add_to_data(command)

            case('cls')
                call clear_data()

            case('stat')
                if (n_seq == 0) then
                    call report_error(command//' ??? no data')
                else
                    call print_stats()
                end if

            case('fit')
                ! y on the line fitted to the last list of points
                if (.not. require_operands(1, command)) return
                zs = stack%peek(1)
                if (.not. stats%contains('a')) then
                    call report_error(command//' ??? no fitted line')
                else if (.not. zs%is_real()) then
                    call report_error(command//' ??? needs a real number')
                else
                    z = zs%get_value()
                    call zs%set_value(cmplx(stats%get_value('a')*z%re + stats%get_value('b'), 0, 8))
                    call stack%set(zs,1)
                end if

            case('!')
                if (.not. require_operands(1, command)) return
                zs = stack%peek(1)
                if (zs%is_nonnegative_real()) then
                    call invoke_unary(fact_fr, command)
                else
                    call report_error(command//' ??? needs a real number, 0 or more')
                end if

            case('ncr')
                if (.not. require_operands(2, command)) return
                zs = stack%peek(1)
                us = stack%peek(2)
                if (zs%is_nonnegative_real() .and. us%is_nonnegative_real()) then
                    call invoke_binary(ncr_fr, command)
                else
                    call report_error(command//' ??? needs real numbers, 0 or more')
                end if

            case('npr')
                if (.not. require_operands(2, command)) return
                zs = stack%peek(1)
                us = stack%peek(2)
                if (zs%is_nonnegative_real() .and. us%is_nonnegative_real()) then
                    call invoke_binary(npr_fr, command)
                else
                    call report_error(command//' ??? needs real numbers, 0 or more')
                end if

            case('m0+','m1+','m2+','m3+','m4+','m5+','m6+','m7+','m8+','m9+', &
                 'mi+','m(i)+')
               if (.not. require_operands(1, command)) return
               if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
               if (.not. memory_is_number(m, command)) return
               mem(m) = mem(m) + stack%peek(1)
               if (fin_mode) call tidy_value(mem(m), CLEAN)

            case('m0-','m1-','m2-','m3-','m4-','m5-','m6-','m7-','m8-','m9-', &
                 'mi-','m(i)-')
               if (.not. require_operands(1, command)) return
               if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
               if (.not. memory_is_number(m, command)) return
               mem(m) = mem(m) - stack%peek(1)
               if (fin_mode) call tidy_value(mem(m), CLEAN)

            case('m0*','m1*','m2*','m3*','m4*','m5*','m6*','m7*','m8*','m9*', &
                 'mi*','m(i)*')
               if (.not. require_operands(1, command)) return
               if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
               if (.not. memory_is_number(m, command)) return
               mem(m) = mem(m) * stack%peek(1)
               if (fin_mode) call tidy_value(mem(m), CLEAN)

            case('m0/','m1/','m2/','m3/','m4/','m5/','m6/','m7/','m8/','m9/', &
                 'mi/','m(i)/')
               if (.not. require_operands(1, command)) return
               if (.not. memory_named(command(2:len_trim(command)-1), command, m)) return
               if (.not. memory_is_number(m, command)) return
               mem(m) = mem(m) / stack%peek(1)
               if (fin_mode) call tidy_value(mem(m), CLEAN)

            case('st0','st1','st2','st3','st4','st5','st6','st7','st8','st9', &
                 'sti','st(i)')
               if (.not. require_operands(1, command, matrix_ok=.true.)) return
               if (.not. memory_named(trim(command(3:)), command, m)) return
               mem(m) = stack%peek(1)

            case('sw0','sw1','sw2','sw3','sw4','sw5','sw6','sw7','sw8','sw9', &
                 'swi','sw(i)')
               if (.not. require_operands(1, command, matrix_ok=.true.)) return
               if (.not. memory_named(trim(command(3:)), command, m)) return
               zs = stack%peek(1)
               call stack%set(mem(m))
               mem(m) = zs

            case('rc0','rc1','rc2','rc3','rc4','rc5','rc6','rc7','rc8','rc9', &
                 'rci','rc(i)')
               if (.not. memory_named(trim(command(3:)), command, m)) return
               call stack%push(mem(m))

            case('cl0','cl1','cl2','cl3','cl4','cl5','cl6','cl7','cl8','cl9', &
                 'cli','cl(i)')
               if (.not. memory_named(trim(command(3:)), command, m)) return
               mem(m) = rpn_t()

            case('msh')
                block
                    integer :: i
                    write(6,'(i3,a,dt)') (i,': ',mem(i),i=0,MEM_I-1)
                    write(6,'(a,dt)') '  i: ',mem(MEM_I)
                end block

            case('fix0','fix1','fix2','fix3','fix4','fix5','fix6','fix7','fix8','fix9')
               read(command(4:4),'(i1)') m
               call set_places(m)
               call set_int_display(.false.)

            case('ints')
               call set_int_display(.true.)

            case('noints')
               call set_int_display(.false.)

            case('DEG','deg','DEGREES','degrees')
                call toggle_degrees_mode(.true.)

            case('RAD','rad','RADIANS','radians')
                call toggle_degrees_mode(.false.)

            case('mC','COMPLEX','complex')
               complex_mode = .true.

            case('mR','REAL','real')
               complex_mode = .false.

            case('cres')
               real_results = .false.

            case('rres')
               real_results = .true.

            case('fin')
               call set_int_display(.false.)
               fin_mode = .true.

            case('nofin')
               fin_mode = .false.

            case('point')
               call set_decimal_comma(.false.)

            case('comma')
               call set_decimal_comma(.true.)

            case('mV','VERBOSE','verbose')
               veMode = .true.

            case('mT','TERSE','terse')
               ! the window (-w) reads the whole stack: it stays verbose there
               if (.not. listing) veMode = .false.

            case('?')
               write(6,advance='no',fmt='(a)') 'Status: '
               write(6,advance='no',fmt='(2a)') merge('degrees','radians',degrees_mode),' ; '
               write(6,advance='no',fmt='(a,i0)') 'dp = ',get_places()
               if (get_int_display()) write(6,advance='no',fmt='(a)') ' ; ints'
               if (complex_mode) then
                  write(6,advance='no',fmt='(a)') ' ; mode = complex'
               else
                  write(6,advance='no',fmt='(a)') ' ; mode = real'
                  if (real_results) write(6,advance='no',fmt='(a)') ' ; rres'
               end if
               write(6,advance='no',fmt='(2a)') ' ; decimal = ',merge('comma','point',decimal_mark() == ',')
               if (fin_mode) write(6,advance='no',fmt='(a)') ' ; finance'
               write(6,advance='no',fmt='(2a)') ' ; units = ',unit_to%names()
               write(6,advance='no',fmt='(a,i0)') ' ; stack size = ',stack%get_size()
               write(6,'(a/)') ''

            case('to','→','->')
               pending_to = .true.

            case('x=0','x!=0','x≠0','x<0','x>0','x<=0','x≤0','x>=0','x≥0', &
                 'x=y','x!=y','x≠y','x<y','x>y','x<=y','x≤y','x>=y','x≥y')
               call apply_test(command)

            case('sf0','sf1','sf2','sf3','sf4','sf5','sf6','sf7','sf8','sf9')
               m = index('0123456789', command(3:3)) - 1
               flags(m) = .true.

            case('cf0','cf1','cf2','cf3','cf4','cf5','cf6','cf7','cf8','cf9')
               m = index('0123456789', command(3:3)) - 1
               flags(m) = .false.

            case('fs?0','fs?1','fs?2','fs?3','fs?4','fs?5','fs?6','fs?7','fs?8','fs?9')
               m = index('0123456789', command(4:4)) - 1
               skip_next = .not. flags(m)

            case('fc?0','fc?1','fc?2','fc?3','fc?4','fc?5','fc?6','fc?7','fc?8','fc?9')
               m = index('0123456789', command(4:4)) - 1
               skip_next = flags(m)

            case('isg0','isg1','isg2','isg3','isg4','isg5','isg6','isg7','isg8','isg9', &
                 'dse0','dse1','dse2','dse3','dse4','dse5','dse6','dse7','dse8','dse9', &
                 'isgi','isg(i)','dsei','dse(i)')
               if (.not. memory_named(trim(command(4:)), command, m)) return
               call apply_counter(command, m)

            case('pse')
               call stack%print(veMode)
               flush(6)
               if (running) halt_request = input_waiting(PSE_MS)

            case('help','h')
               call help

            case default
                ! Units: '→mm' sets a target; a bare unit name converts x; a
                ! quantity literal pushes its metric value. Anything else keeps
                ! the reading below.
                if (index(command, '→') == 1) then
                    call set_to(command(len('→')+1:))
                    return
                end if
                if (index(command, '->') == 1) then
                    call set_to(command(len('->')+1:))
                    return
                end if
                if (is_unit(command)) then
                    call apply_unit(command)
                    return
                end if
                quantity: block
                    type(quantity_t) :: q
                    character(len=:), allocatable :: s
                    call unit_to%set_angle(degrees_mode)
                    q = parse_quantity(command, decimal_mark(), unit_to)
                    if (q%status == Q_NOT_QUANTITY) exit quantity
                    if (q%ok()) then
                        call stack%push(cmplx(q%value,0.0d0,8))
                        if (interactive) then
                            call to_string(q%value, s)
                            write(6,'(a)') command//' = '//s//' '//q%label()
                        end if
                    else
                        call report_error(command//' ??? '//q%reason())
                    end if
                    return
                end block quantity

                ! A value: a statistic by name (real mode), or a number, a
                ! constant or a complex number in any of its forms
                value: block
                    logical :: cart
                    if (.not. complex_mode .and. .not. constants%contains(command) &
                        .and. stats%contains(command)) then
                        call stack%push(cmplx(stats%get_value(command),0.0d0,8))
                        exit value
                    end if
                    if (.not. read_value(command, z, cart)) exit calc
                    if (cart .or. complex_mode) then
                        call stack%push(z, cart)
                    else
                        ! real mode works on cartesian values only
                        call zs%set_value(z, is_cartesian=.false.)
                        call stack%push(to_cartesian(zs))
                    end if
                end block value
            end select
            return
        end block calc

        ! Not the calculator's: a label of the program, or unknown
        if (prog%find(command) > 0) then
            call_label = command
        else
            call report_error(command//' ???')
        end if
        return

    end subroutine calc_token

end submodule calc_token_sm
