!> Rules of a falling-block puzzle game, independent of any user interface.
!>
!> The board is `board_width` x `board_height` cells; column 1 is on the left and
!> row 1 is at the top. The top `hidden_rows` rows are a buffer above the visible
!> field. Each cell holds 0 (empty) or the kind (1..7) of the piece that filled it.
!>
!> The game is driven by two kinds of calls:
!>  * `press` / `release` when the player presses or releases a control, and
!>  * `update(dt)` regularly with the elapsed time in milliseconds, which applies
!>    gravity, lock delay, auto-repeat of held moves and the line-clear pause.
module fetris_game

    use iso_fortran_env, only: int64
    implicit none
    private

    integer, parameter, public :: board_width = 10
    integer, parameter, public :: board_height = 22   !! including the hidden rows
    integer, parameter, public :: hidden_rows = 2     !! rows above the visible field
    integer, parameter, public :: num_kinds = 7
    integer, parameter, public :: preview_count = 3   !! upcoming pieces shown to the player

    ! piece kinds
    integer, parameter, public :: PIECE_I = 1, PIECE_O = 2, PIECE_T = 3, PIECE_S = 4, &
                                  PIECE_Z = 5, PIECE_J = 6, PIECE_L = 7

    ! player actions
    integer, parameter, public :: ACT_LEFT = 1, ACT_RIGHT = 2, ACT_SOFT_DROP = 3, ACT_HARD_DROP = 4, &
                                  ACT_ROTATE_CW = 5, ACT_ROTATE_CCW = 6, ACT_HOLD = 7
    integer, parameter :: num_actions = 7

    ! timing, in milliseconds
    real, parameter, public :: das_delay = 160.0          !! hold time before a sideways move repeats
    real, parameter, public :: arr_interval = 45.0        !! time between repeated sideways moves
    real, parameter, public :: soft_drop_interval = 35.0  !! fall time per row while soft dropping
    real, parameter, public :: lock_delay = 500.0         !! time a grounded piece waits before locking
    real, parameter, public :: clear_delay = 250.0        !! pause while completed rows flash
    integer, parameter :: max_lock_resets = 15            !! moves that may restart the lock delay

    ! piece shapes: cells (x, y) inside a box_size x box_size box, y down, in spawn orientation
    integer, parameter :: box_size(num_kinds) = [4, 2, 3, 3, 3, 3, 3]
    integer, parameter :: base_x(4, num_kinds) = reshape([ &
        0, 1, 2, 3, &   ! I
        0, 1, 0, 1, &   ! O
        1, 0, 1, 2, &   ! T
        1, 2, 0, 1, &   ! S
        0, 1, 1, 2, &   ! Z
        0, 0, 1, 2, &   ! J
        2, 0, 1, 2], [4, num_kinds])   ! L
    integer, parameter :: base_y(4, num_kinds) = reshape([ &
        1, 1, 1, 1, &
        0, 0, 1, 1, &
        0, 1, 1, 1, &
        0, 0, 1, 1, &
        0, 0, 1, 1, &
        0, 1, 1, 1, &
        0, 1, 1, 1], [4, num_kinds])

    ! offsets (dx, dy) tried, in order, when a rotation is blocked
    integer, parameter :: num_kicks = 8
    integer, parameter :: kick_dx(num_kicks) = [0, -1, 1, 0, -1, 1, -2, 2]
    integer, parameter :: kick_dy(num_kicks) = [0, 0, 0, -1, -1, -1, 0, 0]

    ! points for clearing 1..4 rows at once (multiplied by the level)
    integer, parameter :: clear_points(4) = [100, 300, 500, 800]

    !> The complete state of one game.
    type, public :: game_t
        integer :: board(board_width, board_height) = 0
        ! the falling piece (kind 0: none, e.g. while rows are being cleared)
        integer :: kind = 0
        integer :: rot = 0              !! rotation 0..3, clockwise quarter turns
        integer :: x = 0, y = 0         !! board position of the piece's box (top-left)
        integer :: hold = 0             !! held piece kind (0: none)
        logical :: hold_used = .false.  !! hold already used for the current piece
        integer :: queue(2*num_kinds) = 0   !! upcoming pieces, queue(1) next
        integer :: queue_len = 0
        integer :: score = 0
        integer :: lines = 0
        integer :: level = 1
        integer :: last_clear = 0       !! rows cleared by the most recent clear
        integer :: clear_count = 0      !! number of clears so far (UI can watch it change)
        logical :: over = .false.
        logical :: paused = .false.
        logical :: clearing = .false.   !! completed rows are flashing
        logical :: cleared_rows(board_height) = .false.
        ! timers (ms)
        real :: gravity_timer = 0.0
        real :: lock_timer = 0.0
        real :: clear_timer = 0.0
        integer :: lock_resets = 0
        integer :: lowest_y = 0         !! lowest row reached by the current piece
        ! controls held down
        logical :: held(num_actions) = .false.
        real :: held_time(num_actions) = 0.0
        real :: repeat_timer(num_actions) = 0.0
        integer :: shift_dir = 0        !! ACT_LEFT or ACT_RIGHT: the sideways move that repeats
        integer(int64) :: rng = 88172645463325252_int64
    contains
        procedure :: new => game_new
        procedure :: update => game_update
        procedure :: press => game_press
        procedure :: release => game_release
        procedure :: set_paused => game_set_paused
        procedure :: fits => game_fits
        procedure :: ghost_y => game_ghost_y
        procedure :: spawn => game_spawn
        procedure :: next_piece => game_next_piece
    end type game_t

    public :: piece_cells, gravity_interval

contains

    !> Board cells (cx(i), cy(i)) covered by a piece of `kind` in rotation `rot` with its box at (x, y).
    pure subroutine piece_cells(kind, rot, x, y, cx, cy)
        integer, intent(in) :: kind, rot, x, y
        integer, intent(out) :: cx(4), cy(4)
        integer :: i, r, n, px, py, t
        n = box_size(kind)
        do i = 1, 4
            px = base_x(i, kind)
            py = base_y(i, kind)
            do r = 1, modulo(rot, 4)     ! clockwise quarter turn (y down): (x, y) -> (n-1-y, x)
                t = px
                px = n - 1 - py
                py = t
            end do
            cx(i) = x + px
            cy(i) = y + py
        end do
    end subroutine piece_cells

    !> Milliseconds per row of fall at `level`.
    pure real function gravity_interval(level)
        integer, intent(in) :: level
        gravity_interval = max(40.0, 800.0 * 0.82**(level - 1))
    end function gravity_interval

    !> Start a new game. A nonzero `seed` gives a reproducible piece sequence.
    subroutine game_new(self, seed)
        class(game_t), intent(inout) :: self
        integer, intent(in), optional :: seed
        integer(int64) :: s
        real :: r
        if (present(seed)) then
            s = int(seed, int64)
        else
            call random_seed()
            call random_number(r)
            s = int(r * 2147483647.0, int64)
        end if
        call reset(self)
        self%rng = ieor(88172645463325252_int64, s * 2654435761_int64)
        if (self%rng == 0) self%rng = 88172645463325252_int64
        call refill_queue(self)
        call self%spawn(self%next_piece())
    end subroutine game_new

    !> Advance the game by `dt` milliseconds.
    subroutine game_update(self, dt)
        class(game_t), intent(inout) :: self
        real, intent(in) :: dt
        real :: interval
        integer :: a, dx

        if (self%over .or. self%paused) return

        ! controls held down keep charging during the line-clear pause
        do a = 1, num_actions
            if (self%held(a)) self%held_time(a) = self%held_time(a) + dt
        end do

        if (self%clearing) then
            self%clear_timer = self%clear_timer - dt
            if (self%clear_timer <= 0.0) then
                call collapse_rows(self)
                call self%spawn(self%next_piece())
            end if
            return
        end if
        if (self%kind == 0) return

        ! auto-repeat of the sideways move
        a = self%shift_dir
        if (a /= 0) then
            if (self%held(a) .and. self%held_time(a) >= das_delay) then
                dx = merge(-1, 1, a == ACT_LEFT)
                self%repeat_timer(a) = self%repeat_timer(a) + dt
                do while (self%repeat_timer(a) >= arr_interval)
                    self%repeat_timer(a) = self%repeat_timer(a) - arr_interval
                    if (.not. try_move(self, dx, 0)) then
                        self%repeat_timer(a) = 0.0
                        exit
                    end if
                end do
            end if
        end if

        ! gravity (faster while soft dropping, which also scores a point per row)
        interval = gravity_interval(self%level)
        if (self%held(ACT_SOFT_DROP)) interval = min(interval, soft_drop_interval)
        if (self%fits(self%kind, self%rot, self%x, self%y + 1)) then
            self%gravity_timer = self%gravity_timer + dt
            do while (self%gravity_timer >= interval)
                self%gravity_timer = self%gravity_timer - interval
                if (.not. try_move(self, 0, 1)) exit
                if (self%held(ACT_SOFT_DROP)) self%score = self%score + 1
            end do
        end if

        ! lock delay once the piece rests on something
        if (self%fits(self%kind, self%rot, self%x, self%y + 1)) then
            self%lock_timer = 0.0
        else
            self%gravity_timer = 0.0
            self%lock_timer = self%lock_timer + dt
            if (self%lock_timer >= lock_delay) call lock_piece(self)
        end if
    end subroutine game_update

    !> The player pressed the control for `action`.
    subroutine game_press(self, action)
        class(game_t), intent(inout) :: self
        integer, intent(in) :: action
        integer :: drop, tmp
        logical :: moved

        if (self%over .or. self%paused) return
        if (action < 1 .or. action > num_actions) return
        self%held(action) = .true.
        self%held_time(action) = 0.0
        self%repeat_timer(action) = 0.0
        if (action == ACT_LEFT .or. action == ACT_RIGHT) self%shift_dir = action
        if (self%clearing .or. self%kind == 0) return

        select case (action)
        case (ACT_LEFT)
            moved = try_move(self, -1, 0)
        case (ACT_RIGHT)
            moved = try_move(self, 1, 0)
        case (ACT_SOFT_DROP)
            if (try_move(self, 0, 1)) self%score = self%score + 1
            self%gravity_timer = 0.0
        case (ACT_HARD_DROP)
            drop = self%ghost_y() - self%y
            self%y = self%y + drop
            self%score = self%score + 2 * drop
            call lock_piece(self)
        case (ACT_ROTATE_CW)
            moved = try_rotate(self, 1)
        case (ACT_ROTATE_CCW)
            moved = try_rotate(self, -1)
        case (ACT_HOLD)
            if (.not. self%hold_used) then
                tmp = self%hold
                self%hold = self%kind
                if (tmp == 0) tmp = self%next_piece()
                call self%spawn(tmp)
                self%hold_used = .true.
            end if
        end select
    end subroutine game_press

    !> The player released the control for `action`.
    subroutine game_release(self, action)
        class(game_t), intent(inout) :: self
        integer, intent(in) :: action
        integer :: other
        if (action < 1 .or. action > num_actions) return
        self%held(action) = .false.
        if (action == self%shift_dir) then
            ! the other direction, if still held, takes over (and restarts its delay)
            other = merge(ACT_RIGHT, ACT_LEFT, action == ACT_LEFT)
            if (action == ACT_LEFT .or. action == ACT_RIGHT) then
                if (self%held(other)) then
                    self%shift_dir = other
                    self%held_time(other) = 0.0
                    self%repeat_timer(other) = 0.0
                else
                    self%shift_dir = 0
                end if
            end if
        end if
    end subroutine game_release

    !> Pause or resume. Controls held when pausing are forgotten.
    subroutine game_set_paused(self, paused)
        class(game_t), intent(inout) :: self
        logical, intent(in) :: paused
        if (self%over) return
        self%paused = paused
        self%held = .false.
        self%shift_dir = 0
    end subroutine game_set_paused

    !> True if a piece of `kind` in rotation `rot` at (x, y) is inside the board and overlaps nothing.
    pure logical function game_fits(self, kind, rot, x, y)
        class(game_t), intent(in) :: self
        integer, intent(in) :: kind, rot, x, y
        integer :: cx(4), cy(4), i
        call piece_cells(kind, rot, x, y, cx, cy)
        game_fits = .false.
        do i = 1, 4
            if (cx(i) < 1 .or. cx(i) > board_width) return
            if (cy(i) < 1 .or. cy(i) > board_height) return
            if (self%board(cx(i), cy(i)) /= 0) return
        end do
        game_fits = .true.
    end function game_fits

    !> The row the falling piece's box would land on if dropped now.
    pure integer function game_ghost_y(self)
        class(game_t), intent(in) :: self
        game_ghost_y = self%y
        if (self%kind == 0) return
        do while (self%fits(self%kind, self%rot, self%x, game_ghost_y + 1))
            game_ghost_y = game_ghost_y + 1
        end do
    end function game_ghost_y

    !> Put a new piece of `kind` at the top of the field; the game is over if it doesn't fit.
    subroutine game_spawn(self, kind)
        class(game_t), intent(inout) :: self
        integer, intent(in) :: kind
        self%kind = kind
        self%rot = 0
        self%x = (board_width - box_size(kind)) / 2 + 1
        self%y = hidden_rows + 1 - minval(base_y(:, kind))   ! top of the piece on the first visible row
        self%gravity_timer = 0.0
        self%lock_timer = 0.0
        self%lock_resets = 0
        self%lowest_y = self%y
        if (.not. self%fits(kind, 0, self%x, self%y)) self%over = .true.
    end subroutine game_spawn

    !> Take the next piece from the queue.
    function game_next_piece(self) result(kind)
        class(game_t), intent(inout) :: self
        integer :: kind
        kind = self%queue(1)
        self%queue(1:self%queue_len - 1) = self%queue(2:self%queue_len)
        self%queue(self%queue_len) = 0
        self%queue_len = self%queue_len - 1
        call refill_queue(self)
    end function game_next_piece

    ! ---- internals

    !> Set every component to its default (intent(out) does it).
    subroutine reset(self)
        type(game_t), intent(out) :: self
    end subroutine reset

    !> Keep at least `preview_count + 1` pieces queued, adding shuffled sets of all seven kinds.
    subroutine refill_queue(self)
        type(game_t), intent(inout) :: self
        integer :: bag(num_kinds), i, j, tmp
        do while (self%queue_len <= preview_count)
            bag = [(i, i = 1, num_kinds)]
            do i = num_kinds, 2, -1
                j = random_int(self, i)
                tmp = bag(i)
                bag(i) = bag(j)
                bag(j) = tmp
            end do
            self%queue(self%queue_len + 1:self%queue_len + num_kinds) = bag
            self%queue_len = self%queue_len + num_kinds
        end do
    end subroutine refill_queue

    !> A random integer in 1..n (xorshift64).
    integer function random_int(self, n)
        type(game_t), intent(inout) :: self
        integer, intent(in) :: n
        self%rng = ieor(self%rng, shiftl(self%rng, 13))
        self%rng = ieor(self%rng, shiftr(self%rng, 7))
        self%rng = ieor(self%rng, shiftl(self%rng, 17))
        random_int = int(modulo(shiftr(self%rng, 11), int(n, int64))) + 1
    end function random_int

    !> Move the falling piece by (dx, dy) if it fits.
    logical function try_move(self, dx, dy) result(moved)
        type(game_t), intent(inout) :: self
        integer, intent(in) :: dx, dy
        moved = self%fits(self%kind, self%rot, self%x + dx, self%y + dy)
        if (moved) then
            self%x = self%x + dx
            self%y = self%y + dy
            call after_move(self)
        end if
    end function try_move

    !> Rotate the falling piece by `dir` quarter turns (+1 clockwise), shifting it if blocked.
    logical function try_rotate(self, dir) result(rotated)
        type(game_t), intent(inout) :: self
        integer, intent(in) :: dir
        integer :: k, r
        rotated = .false.
        if (self%kind == PIECE_O) return
        r = modulo(self%rot + dir, 4)
        do k = 1, num_kicks
            if (self%fits(self%kind, r, self%x + kick_dx(k), self%y + kick_dy(k))) then
                self%rot = r
                self%x = self%x + kick_dx(k)
                self%y = self%y + kick_dy(k)
                call after_move(self)
                rotated = .true.
                return
            end if
        end do
    end function try_rotate

    !> Bookkeeping after the falling piece moved: a few moves restart the lock delay.
    subroutine after_move(self)
        type(game_t), intent(inout) :: self
        if (self%y > self%lowest_y) then
            self%lowest_y = self%y
            self%lock_resets = 0
            self%lock_timer = 0.0
        else if (self%lock_resets < max_lock_resets) then
            self%lock_resets = self%lock_resets + 1
            self%lock_timer = 0.0
        end if
    end subroutine after_move

    !> Fix the falling piece in the board, then score completed rows or spawn the next piece.
    subroutine lock_piece(self)
        type(game_t), intent(inout) :: self
        integer :: cx(4), cy(4), i, n
        call piece_cells(self%kind, self%rot, self%x, self%y, cx, cy)
        do i = 1, 4
            self%board(cx(i), cy(i)) = self%kind
        end do
        self%kind = 0
        self%hold_used = .false.

        if (all(cy <= hidden_rows)) then   ! locked entirely above the visible field
            self%over = .true.
            return
        end if

        self%cleared_rows = all(self%board /= 0, dim=1)
        n = count(self%cleared_rows)
        if (n > 0) then
            self%score = self%score + clear_points(n) * self%level
            self%lines = self%lines + n
            self%level = 1 + self%lines / 10
            self%last_clear = n
            self%clear_count = self%clear_count + 1
            self%clearing = .true.
            self%clear_timer = clear_delay
        else
            call self%spawn(self%next_piece())
        end if
    end subroutine lock_piece

    !> Remove the completed rows, moving the rows above them down.
    subroutine collapse_rows(self)
        type(game_t), intent(inout) :: self
        integer :: src, dst
        dst = board_height
        do src = board_height, 1, -1
            if (self%cleared_rows(src)) cycle
            self%board(:, dst) = self%board(:, src)
            dst = dst - 1
        end do
        self%board(:, 1:dst) = 0
        self%cleared_rows = .false.
        self%clearing = .false.
    end subroutine collapse_rows

end module fetris_game
