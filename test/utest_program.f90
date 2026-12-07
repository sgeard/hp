!! Unit tests for hp_program: the program store on its own, without the
!! calculator.
program utest_program
    use hp_program
    implicit none

    integer :: n_passed = 0, n_failed = 0
    type(program_t) :: p
    type(step_t)    :: s
    integer         :: stat, i, n0

    ! --- what a token is ---
    call check(step_kind('lbl') == STEP_LBL .and. step_kind('gto') == STEP_GTO .and. &
               step_kind('gsb') == STEP_GSB, 'lbl, gto and gsb are control words')
    call check(step_kind('rtn') == STEP_RTN .and. step_kind('stop') == STEP_STOP, &
               'rtn and stop are control words')
    call check(step_kind('sin') == STEP_CALC .and. step_kind('LBL') == STEP_CALC, &
               'anything else is a calculator token (case matters)')
    call check(needs_label(STEP_LBL) .and. needs_label(STEP_GTO) .and. needs_label(STEP_GSB), &
               'lbl, gto and gsb take a label')
    call check(step_kind('solve') == STEP_SOLVE .and. step_kind('integ') == STEP_INTEG .and. &
               needs_label(STEP_SOLVE) .and. needs_label(STEP_INTEG), 'solve and integ are control words that take one')
    call check(step_word(STEP_GSB) == 'gsb' .and. step_word(STEP_SOLVE) == 'solve' .and. &
               step_word(STEP_INTEG) == 'integ' .and. step_word(STEP_CALC) == '', 'each such kind has its word')
    call check(.not. (needs_label(STEP_RTN) .or. needs_label(STEP_STOP) .or. needs_label(STEP_CALC)), &
               'the other kinds take none')

    ! --- recording ---
    call check(p%size() == 0 .and. p%pc() == 0 .and. p%depth() == 0, 'a new program is empty, at the top')
    call p%record(STEP_LBL, 'a', stat)
    call check(stat == 0 .and. p%size() == 1, 'a label is recorded')
    call p%record(STEP_CALC, 'sq', stat)
    call p%record(STEP_GSB, 'b', stat)
    call p%record(STEP_RTN, 'rtn', stat)
    call p%record(STEP_LBL, 'b', stat)
    call p%record(STEP_GTO, 'a', stat)
    call check(p%size() == 6, 'steps are appended')
    call p%record(STEP_LBL, 'a', stat)
    call check(stat == 1 .and. p%size() == 6, 'a label can be defined only once')
    call check(p%find('a') == 1 .and. p%find('b') == 5, 'find gives the line of a label')
    call check(p%find('sq') == 0 .and. p%find('c') == 0, 'find gives 0 for what is not a label')
    s = p%step(2)
    call check(s%kind == STEP_CALC .and. s%text == 'sq', 'a step keeps its kind and text')
    s = p%step(7)
    call check(s%kind == STEP_RTN, 'past the end is a return')
    s = p%step(0)
    call check(s%kind == STEP_RTN, 'before the start is a return')
    call check(p%line(1) == '001 lbl a' .and. p%line(2) == '002 sq' .and. &
               p%line(3) == '003 gsb b' .and. p%line(4) == '004 rtn' .and. &
               p%line(6) == '006 gto a', 'steps are listed with their numbers')

    ! --- the program counter ---
    call p%start(1)
    call check(p%pc() == 1, 'start stands at a line')
    call p%advance(PC_NEXT, 0, stat)
    call check(p%pc() == 2 .and. stat == 0, 'next moves on one')
    call p%advance(PC_SKIP, 0, stat)
    call check(p%pc() == 4, 'skip moves on two')
    call p%advance(PC_JUMP, 3, stat)
    call check(p%pc() == 3 .and. p%depth() == 0, 'a jump leaves nothing pending')
    call p%advance(PC_CALL, 5, stat)
    call check(p%pc() == 5 .and. p%depth() == 1, 'a call goes to its line, one return pending')
    call p%advance(PC_RETURN, 0, stat)
    call check(p%pc() == 4 .and. p%depth() == 0, 'a return comes back to the step after the call')
    call p%advance(PC_RETURN, 0, stat)
    call check(p%pc() == 0 .and. stat == 0, 'a return with none pending ends at the top')

    ! --- the return stack is bounded ---
    call p%start(1)
    stat = 0
    do i = 1, RET_DEPTH
        if (stat == 0) call p%advance(PC_CALL, 1, stat)
    end do
    call check(stat == 0 .and. p%depth() == RET_DEPTH, 'RET_DEPTH calls can be pending')
    call p%advance(PC_CALL, 1, stat)
    call check(stat == 1 .and. p%depth() == RET_DEPTH .and. p%pc() == 1, &
               'one more is refused and nothing moves')
    call p%start(5)
    call check(p%pc() == 5 .and. p%depth() == 0, 'start forgets the pending returns')
    call p%reset()
    call check(p%pc() == 0, 'reset goes back to the top')

    ! --- growth and clearing ---
    do i = 1, 100
        call p%record(STEP_CALC, '+', stat)
    end do
    call check(p%size() == 106 .and. p%find('b') == 5 .and. p%line(106) == '106 +', &
               'the store grows and keeps what it had')
    call p%start(3)
    call p%clear()
    call check(p%size() == 0 .and. p%pc() == 0 .and. p%find('a') == 0, 'clear forgets everything')
    call p%record(STEP_LBL, 'a', stat)
    call check(stat == 0 .and. p%size() == 1, 'and the program can be recorded again')

    ! --- the edit pointer ---
    call p%clear()
    call check(p%at() == 0, 'the edit pointer of an empty program is before step 1')
    call p%record(STEP_LBL, 'a', stat)
    call p%record(STEP_CALC, '1', stat)
    call p%record(STEP_CALC, '+', stat)
    call check(p%at() == 3, 'the pointer follows the step recorded')
    call p%move(1, stat)
    call check(stat == 0 .and. p%at() == 1, 'move puts the pointer at a line')
    call p%record(STEP_CALC, 'sq', stat)
    call check(p%size() == 4 .and. p%at() == 2 .and. p%line(1) == '001 lbl a' .and. &
               p%line(2) == '002 sq' .and. p%line(3) == '003 1' .and. p%line(4) == '004 +', &
               'a step is inserted after the pointer')
    call p%move(0, stat)
    call p%record(STEP_CALC, 'first', stat)
    call check(p%line(1) == '001 first' .and. p%find('a') == 2 .and. p%at() == 1, &
               'at 0 a step is inserted before the first')
    call p%move(6, stat)
    call check(stat == 1 .and. p%at() == 1, 'move refuses a line past the end')
    call p%move(-1, stat)
    call check(stat == 1 .and. p%at() == 1, 'and one before the top')
    call p%move(3, stat)
    call p%delete(stat)
    call check(stat == 0 .and. p%size() == 4 .and. p%at() == 2 .and. p%line(3) == '003 1', &
               'delete removes the step at the pointer, which moves back')
    call p%move(2, stat)
    call p%delete(stat)
    call check(p%find('a') == 0, 'a deleted label is gone')
    call p%record(STEP_LBL, 'a', stat)
    call check(stat == 0 .and. p%find('a') == 2, 'and its name can be used again')
    call p%move(0, stat)
    call p%delete(stat)
    call check(stat == 1 .and. p%size() == 4, 'there is nothing to delete at 0')
    call p%move(p%size(), stat)
    call p%delete(stat)
    call check(stat == 0 .and. p%size() == 3 .and. p%at() == 3, 'the last step can be deleted')

    ! --- editing and the run ---
    call p%start(2)
    call p%advance(PC_CALL, 3, stat)
    call p%move(1, stat)
    call check(p%pc() == 3 .and. p%depth() == 1, 'moving the pointer leaves the run alone')
    call p%back()
    call check(p%pc() == 2 .and. p%depth() == 1, 'back moves the counter one step, calls kept')
    call p%back()
    call p%back()
    call p%back()
    call check(p%pc() == 0, 'back stops at the top')
    call p%start(2)
    call p%advance(PC_CALL, 3, stat)
    call p%record(STEP_CALC, '2', stat)
    call check(p%pc() == 0 .and. p%depth() == 0, 'an insertion ends the run')
    call p%start(2)
    call p%delete(stat)
    call check(p%pc() == 0, 'and so does a deletion')
    call p%clear()
    call check(p%at() == 0, 'clear puts the pointer back')

    ! --- solve and integ steps, and coming back from a function ---
    call p%clear()
    call p%record(STEP_LBL, 'f', stat)
    call p%record(STEP_SOLVE, 'f', stat)
    call p%record(STEP_INTEG, 'f', stat)
    call check(p%line(2) == '002 solve f' .and. p%line(3) == '003 integ f', 'solve and integ are listed with their label')
    call p%start(2)
    call p%advance(PC_CALL, 1, stat)
    call p%advance(PC_CALL, 1, stat)
    call p%unwind(1, 3)
    call check(p%pc() == 3 .and. p%depth() == 1, 'unwind stands at a line and drops the calls above a depth')
    call p%unwind(5, 2)
    call check(p%pc() == 2 .and. p%depth() == 1, 'and never adds any')
    call p%clear()

    ! --- the change counter ---
    n0 = p%changes()
    call p%record(STEP_LBL, 'a', stat)
    call check(p%changes() /= n0, 'recording a step counts as a change')
    n0 = p%changes()
    call p%record(STEP_LBL, 'a', stat)
    call check(stat == 1 .and. p%changes() == n0, 'a refused label does not')
    call p%move(0, stat)
    call p%start(1)
    call check(p%changes() == n0, 'nor do the pointer and the counter moving')
    call p%move(1, stat)
    call p%delete(stat)
    call check(p%changes() /= n0, 'deleting a step counts')
    n0 = p%changes()
    call p%delete(stat)
    call check(stat == 1 .and. p%changes() == n0, 'a refused deletion does not')
    call p%clear()
    call check(p%changes() /= n0, 'clearing counts')

    write(*,'(/a,i0,a,i0)') 'Passed: ', n_passed, '  Failed: ', n_failed
    if (n_failed > 0) error stop 1

contains

    subroutine check(cond, what)
        logical, intent(in)      :: cond
        character(*), intent(in) :: what
        if (cond) then
            n_passed = n_passed + 1
            write(*,'(a)') 'PASS: '//what
        else
            n_failed = n_failed + 1
            write(*,'(a)') 'FAIL: '//what
        end if
    end subroutine check

end program utest_program
