!> Tests of the game rules (no GUI needed).
program test_game

    use fetris_game
    implicit none

    integer :: failures = 0

    call test_shapes()
    call test_new_game()
    call test_walls()
    call test_hard_drop()
    call test_single_clear()
    call test_four_row_clear()
    call test_hold()
    call test_gravity_and_lock()
    call test_lock_resets_are_limited()
    call test_wall_kick()
    call test_auto_repeat()
    call test_top_out()
    call test_pause()
    call test_reproducible()

    if (failures > 0) then
        write(*, '(I0,A)') failures, ' check(s) failed'
        error stop 1
    end if
    write(*, '(A)') 'all game tests passed'

contains

    subroutine check(ok, msg)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: msg
        if (.not. ok) then
            failures = failures + 1
            write(*, '(A)') 'FAILED: '//msg
        end if
    end subroutine check

    !> A game with an empty board and a falling piece of `kind`.
    function game_with(kind) result(g)
        integer, intent(in) :: kind
        type(game_t) :: g
        call g%new(seed=1)
        call g%spawn(kind)
    end function game_with

    subroutine test_shapes()
        integer :: k, r, cx(4), cy(4), cx0(4), cy0(4), i, j
        do k = 1, num_kinds
            call piece_cells(k, 0, 0, 0, cx0, cy0)
            do r = 0, 3
                call piece_cells(k, r, 0, 0, cx, cy)
                do i = 1, 4
                    do j = i + 1, 4
                        call check(cx(i) /= cx(j) .or. cy(i) /= cy(j), 'shape cells are distinct')
                    end do
                end do
                call check(all(cx >= 0 .and. cx <= 3 .and. cy >= 0 .and. cy <= 3), 'shape stays in its box')
            end do
            call piece_cells(k, 4, 0, 0, cx, cy)
            call check(all(cx == cx0) .and. all(cy == cy0), 'four turns are a full rotation')
        end do
    end subroutine test_shapes

    subroutine test_new_game()
        type(game_t) :: g
        integer :: seen(num_kinds), all7(num_kinds), i
        call g%new(seed=42)
        call check(g%kind >= 1 .and. g%kind <= num_kinds, 'a piece is falling')
        call check(g%fits(g%kind, g%rot, g%x, g%y), 'spawned piece fits')
        call check(.not. g%over, 'new game is not over')
        call check(g%queue_len > preview_count, 'queue holds the previews')
        ! the first seven pieces are one of each kind
        all7(1) = g%kind
        all7(2:) = g%queue(1:num_kinds - 1)
        seen = 0
        do i = 1, num_kinds
            seen(all7(i)) = seen(all7(i)) + 1
        end do
        call check(all(seen == 1), 'first seven pieces are a full set')
    end subroutine test_new_game

    subroutine test_walls()
        type(game_t) :: g
        integer :: i, cx(4), cy(4)
        g = game_with(PIECE_T)
        do i = 1, 20
            call g%press(ACT_LEFT)
            call g%release(ACT_LEFT)
        end do
        call piece_cells(g%kind, g%rot, g%x, g%y, cx, cy)
        call check(minval(cx) == 1, 'piece stops at the left wall')
        do i = 1, 20
            call g%press(ACT_RIGHT)
            call g%release(ACT_RIGHT)
        end do
        call piece_cells(g%kind, g%rot, g%x, g%y, cx, cy)
        call check(maxval(cx) == board_width, 'piece stops at the right wall')
    end subroutine test_walls

    subroutine test_hard_drop()
        type(game_t) :: g
        integer :: y0, drop
        g = game_with(PIECE_O)
        y0 = g%y
        drop = g%ghost_y() - y0
        call g%press(ACT_HARD_DROP)
        call check(count(g%board(:, board_height) /= 0) == 2, 'O lands on the floor')
        call check(count(g%board(:, board_height - 1) /= 0) == 2, 'O is two rows tall')
        call check(g%score == 2 * drop, 'hard drop scores 2 per row')
        call check(g%kind /= 0, 'next piece spawned')
        call check(.not. g%hold_used, 'hold is available again')
    end subroutine test_hard_drop

    subroutine test_single_clear()
        type(game_t) :: g
        g = game_with(PIECE_I)
        g%board(5:board_width, board_height) = PIECE_Z
        ! horizontal I to the far left
        g%x = 1
        call g%press(ACT_HARD_DROP)
        call check(g%clearing, 'completed row is flashing')
        call check(g%lines == 1 .and. g%last_clear == 1, 'one line counted')
        call check(g%score >= 100, 'single clear scores 100 x level')
        call check(g%kind == 0, 'no piece falls while clearing')
        call g%update(clear_delay + 1.0)
        call check(.not. g%clearing, 'clear finished')
        call check(all(g%board == 0), 'board is empty after clearing its only row')
        call check(g%kind /= 0, 'next piece after clearing')
    end subroutine test_single_clear

    subroutine test_four_row_clear()
        type(game_t) :: g
        integer :: score0
        g = game_with(PIECE_I)
        g%board(1:board_width - 1, board_height - 3:board_height) = PIECE_L
        g%board(1:3, board_height - 4) = PIECE_J   ! stays behind, drops by four
        call g%press(ACT_ROTATE_CW)             ! vertical
        do while (g%fits(g%kind, g%rot, g%x + 1, g%y))
            call g%press(ACT_RIGHT)
            call g%release(ACT_RIGHT)
        end do
        score0 = g%score
        call g%press(ACT_HARD_DROP)
        call check(g%lines == 4 .and. g%last_clear == 4, 'four lines at once')
        call check(g%score - score0 >= 800, 'four-row clear scores 800 x level')
        call g%update(clear_delay + 1.0)
        call check(all(g%board(1:3, board_height) == PIECE_J), 'rows above fall into place')
        call check(count(g%board /= 0) == 3, 'only the leftover row remains')
    end subroutine test_four_row_clear

    subroutine test_hold()
        type(game_t) :: g
        integer :: first, second
        call g%new(seed=7)
        first = g%kind
        second = g%queue(1)
        call g%press(ACT_HOLD)
        call check(g%hold == first, 'piece goes to hold')
        call check(g%kind == second, 'next piece comes in')
        call g%press(ACT_HOLD)
        call check(g%hold == first .and. g%kind == second, 'hold only once per piece')
        call g%press(ACT_HARD_DROP)
        call g%press(ACT_HOLD)
        call check(g%kind == first, 'held piece comes back after a drop')
    end subroutine test_hold

    subroutine test_gravity_and_lock()
        type(game_t) :: g
        integer :: y0
        g = game_with(PIECE_T)
        y0 = g%y
        call g%update(gravity_interval(1) + 1.0)
        call check(g%y == y0 + 1, 'gravity moves the piece down one row')
        g%y = g%ghost_y()
        call g%update(1.0)
        call g%update(lock_delay - 10.0)
        call check(g%kind == PIECE_T .and. all(g%board == 0), 'grounded piece waits before locking')
        call g%update(20.0)
        call check(count(g%board /= 0) == 4, 'grounded piece locks after the delay')
    end subroutine test_gravity_and_lock

    subroutine test_lock_resets_are_limited()
        type(game_t) :: g
        integer :: i
        g = game_with(PIECE_T)
        g%y = g%ghost_y()
        ! keep sliding back and forth: locking can be postponed, but not forever
        do i = 1, 100
            call g%update(lock_delay * 0.6)
            if (g%kind /= PIECE_T .or. count(g%board /= 0) > 0) exit
            call g%press(merge(ACT_LEFT, ACT_RIGHT, mod(i, 2) == 0))
            call g%release(ACT_LEFT)
            call g%release(ACT_RIGHT)
        end do
        call check(count(g%board /= 0) == 4, 'piece eventually locks')
        call check(i < 30, 'lock postponed only a limited number of times')
    end subroutine test_lock_resets_are_limited

    subroutine test_wall_kick()
        type(game_t) :: g
        integer :: cx(4), cy(4)
        g = game_with(PIECE_I)
        call g%press(ACT_ROTATE_CW)    ! vertical
        do while (g%fits(g%kind, g%rot, g%x - 1, g%y))
            call g%press(ACT_LEFT)
            call g%release(ACT_LEFT)
        end do
        call g%press(ACT_ROTATE_CW)    ! horizontal again: must kick away from the wall
        call check(g%rot == 2, 'rotation next to the wall succeeds')
        call piece_cells(g%kind, g%rot, g%x, g%y, cx, cy)
        call check(minval(cx) == 1, 'kicked piece is inside the board')
    end subroutine test_wall_kick

    subroutine test_auto_repeat()
        type(game_t) :: g
        integer :: x0
        g = game_with(PIECE_O)
        x0 = g%x
        call g%press(ACT_LEFT)
        call check(g%x == x0 - 1, 'press moves immediately')
        call g%update(das_delay - 1.0)
        call check(g%x == x0 - 1, 'no repeat before the delay')
        call g%update(1.0 + 2 * arr_interval)
        call check(g%x == x0 - 3, 'held key repeats after the delay')
        call g%release(ACT_LEFT)
        call g%update(10 * arr_interval)
        call check(g%x == x0 - 3, 'released key stops repeating')
    end subroutine test_auto_repeat

    subroutine test_top_out()
        type(game_t) :: g
        call g%new(seed=3)
        g%board(:, hidden_rows + 1:board_height) = PIECE_S
        g%board(1, hidden_rows + 1:board_height) = 0   ! no complete rows
        call g%spawn(PIECE_T)
        call check(g%over, 'blocked spawn ends the game')
        call g%press(ACT_LEFT)
        call g%update(1000.0)
        call check(g%over, 'nothing happens after game over')
    end subroutine test_top_out

    subroutine test_pause()
        type(game_t) :: g
        integer :: y0
        g = game_with(PIECE_T)
        y0 = g%y
        call g%set_paused(.true.)
        call g%update(10 * gravity_interval(1))
        call g%press(ACT_HARD_DROP)
        call check(g%y == y0 .and. all(g%board == 0), 'paused game does not move')
        call g%set_paused(.false.)
        call g%update(gravity_interval(1) + 1.0)
        call check(g%y == y0 + 1, 'resumed game moves')
    end subroutine test_pause

    subroutine test_reproducible()
        type(game_t) :: a, b
        call a%new(seed=123)
        call b%new(seed=123)
        call check(a%kind == b%kind .and. all(a%queue == b%queue), 'same seed, same pieces')
        call b%new(seed=124)
        call check(a%kind /= b%kind .or. any(a%queue /= b%queue), 'different seed, different pieces')
    end subroutine test_reproducible

end program test_game
