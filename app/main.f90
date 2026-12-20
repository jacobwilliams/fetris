!> The Fetris window: draws the game with QPainter on a QtfWidget and feeds it
!> keyboard input and time from a QTimer.
module fetris_ui

    use qt
    use fetris_game
    use iso_c_binding, only: c_double
    use iso_fortran_env, only: int64
    implicit none
    private

    integer, parameter :: dp = c_double
    integer, parameter :: frame_ms = 16            !! timer interval (about 60 frames per second)
    integer, parameter :: visible_rows = board_height - hidden_rows
    integer, parameter :: layout_cols = 19         !! margin + board + gap + side panel + margin, in cells
    integer, parameter :: layout_rows = 22         !! margin + visible rows + margin, in cells
    real(dp), parameter :: panel_cols = 6.0_dp

    ! colors
    type(QColor), parameter :: bg_color = QColor(21, 23, 33)
    type(QColor), parameter :: well_color = QColor(31, 34, 48)
    type(QColor), parameter :: grid_color = QColor(41, 45, 62)
    type(QColor), parameter :: frame_color = QColor(74, 80, 106)
    type(QColor), parameter :: text_color = QColor(216, 222, 233)
    type(QColor), parameter :: dim_text_color = QColor(130, 138, 160)
    type(QColor), parameter :: accent_color = QColor(242, 193, 78)
    type(QColor), parameter :: piece_colors(num_kinds) = [ &
        QColor(240, 113, 103), &   ! I  coral
        QColor(242, 193,  78), &   ! O  sand
        QColor( 79, 179, 169), &   ! T  teal
        QColor(155, 139, 216), &   ! S  lavender
        QColor( 90, 169, 230), &   ! Z  sky
        QColor(229, 143, 176), &   ! J  rose
        QColor(156, 203,  90)]     ! L  lime

    !> Everything the slots need.
    type, public :: ui_t
        type(QMainWindow) :: window
        type(QtfWidget) :: canvas
        type(QTimer) :: timer
        type(QAction) :: pause_action
        type(QSettings) :: settings
        type(game_t) :: game
        integer :: best = 0                !! high score, kept between sessions
        logical :: was_over = .false.
        integer(int64) :: last_clock = -1
        integer :: seen_clears = 0
        real :: banner_time = 0.0          !! ms left to show the "N lines" banner
        character(len=16) :: banner = ''
        ! `--screenshot file.png`: play a scripted opening, save the window and quit
        character(len=:), allocatable :: screenshot
        integer :: script_step = 0
    end type ui_t

    public :: setup_ui

contains

    ! ---- setup

    !> Create the window, menus and timer, and start a game.
    subroutine setup_ui(ui)
        type(ui_t), intent(inout), target :: ui
        type(QMenuBar) :: bar
        type(QMenu) :: game_menu, help_menu
        type(QAction) :: new_action, quit_action, controls_action

        ui%settings = QSettings()
        ! (the screenshot is the same on every machine: no saved high score)
        if (.not. allocated(ui%screenshot)) ui%best = ui%settings%intValue('highScore', 0)

        ui%window = QMainWindow()
        call ui%window%setWindowTitle('Fetris')
        ui%canvas = QtfWidget()
        call ui%canvas%setMinimumSize(layout_cols * 16, layout_rows * 16)
        call ui%window%setCentralWidget(ui%canvas)

        bar = ui%window%menuBar()
        game_menu = bar%addMenu('&Game')
        new_action = QAction('&New Game', ui%window)
        call new_action%setShortcut('Ctrl+N')
        call game_menu%addAction(new_action)
        ui%pause_action = QAction('&Pause', ui%window)
        call ui%pause_action%setCheckable(.true.)
        call ui%pause_action%setShortcut('P')
        call game_menu%addAction(ui%pause_action)
        call game_menu%addSeparator()
        quit_action = QAction('&Quit', ui%window)
        call quit_action%setShortcut('Ctrl+Q')
        call game_menu%addAction(quit_action)
        help_menu = bar%addMenu('&Help')
        controls_action = QAction('&Controls', ui%window)
        call controls_action%setShortcut('F1')
        call help_menu%addAction(controls_action)

        call new_action%triggered%connect(on_new_game, ui)
        call ui%pause_action%toggled%connect(on_pause, ui)
        call quit_action%triggered%connect(on_quit)
        call controls_action%triggered%connect(on_controls, ui)
        call ui%canvas%paintEvent%connect(on_paint, ui)
        call ui%canvas%keyPressEvent%connect(on_key_press, ui)
        call ui%canvas%keyReleaseEvent%connect(on_key_release, ui)
        call ui%canvas%focusOutEvent%connect(on_focus_out, ui)

        call start_game(ui)
        ui%timer = QTimer(ui%window)
        call ui%timer%timeout%connect(on_tick, ui)
        call ui%timer%start(frame_ms)

        call ui%window%resize(layout_cols * 30, layout_rows * 30 + 24)
        call ui%window%show()
        call ui%canvas%setFocus()
    end subroutine setup_ui

    !> Start a new game.
    subroutine start_game(ui)
        type(ui_t), intent(inout) :: ui
        if (allocated(ui%screenshot)) then
            call ui%game%new(seed=2026)
        else
            call ui%game%new()
        end if
        ui%was_over = .false.
        ui%seen_clears = 0
        ui%banner_time = 0.0
        ui%last_clock = -1
        call ui%pause_action%setChecked(.false.)
    end subroutine start_game

    !> Milliseconds since the previous call (0 on the first), at most 100.
    real function elapsed_ms(ui)
        type(ui_t), intent(inout) :: ui
        integer(int64) :: now, rate
        call system_clock(now, rate)
        if (ui%last_clock < 0) then
            elapsed_ms = 0.0
        else
            elapsed_ms = min(100.0, real(now - ui%last_clock) * 1000.0 / real(rate))
        end if
        ui%last_clock = now
    end function elapsed_ms

    ! ---- slots

    !> Advance the game and repaint.
    subroutine on_tick(data)
        class(*), intent(inout), optional :: data
        real :: dt
        select type (ui => data)
        type is (ui_t)
            dt = elapsed_ms(ui)
            if (allocated(ui%screenshot)) then
                call play_script(ui)
                dt = real(frame_ms)
            end if
            call ui%game%update(dt)

            if (ui%game%clear_count /= ui%seen_clears) then
                ui%seen_clears = ui%game%clear_count
                select case (ui%game%last_clear)
                case (1);     ui%banner = 'Single'
                case (2);     ui%banner = 'Double'
                case (3);     ui%banner = 'Triple'
                case default; ui%banner = 'Four rows!'
                end select
                ui%banner_time = 1200.0
            end if
            ui%banner_time = max(0.0, ui%banner_time - dt)

            if (ui%game%over .and. .not. ui%was_over) then
                ui%was_over = .true.
                if (ui%game%score > ui%best .and. .not. allocated(ui%screenshot)) then
                    ui%best = ui%game%score
                    call ui%settings%setValue('highScore', ui%best)
                    call ui%settings%sync()
                end if
            end if
            call ui%canvas%update()
        end select
    end subroutine on_tick

    !> Map a key to a game action (0: not a game key).
    integer function key_action(key)
        integer, intent(in) :: key
        select case (key)
        case (Qt_Key_Left);                   key_action = ACT_LEFT
        case (Qt_Key_Right);                  key_action = ACT_RIGHT
        case (Qt_Key_Down);                   key_action = ACT_SOFT_DROP
        case (Qt_Key_Space);                  key_action = ACT_HARD_DROP
        case (Qt_Key_Up, Qt_Key_X);           key_action = ACT_ROTATE_CW
        case (Qt_Key_Z);                      key_action = ACT_ROTATE_CCW
        case (Qt_Key_C, Qt_Key_Shift);        key_action = ACT_HOLD
        case default;                         key_action = 0
        end select
    end function key_action

    !> Game controls; Escape pauses, Enter starts a new game when one is over.
    subroutine on_key_press(event, data)
        type(QKeyEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        integer :: action
        select type (ui => data)
        type is (ui_t)
            if (event%isAutoRepeat()) return      ! the game repeats held moves itself
            select case (event%key())
            case (Qt_Key_Escape)
                if (.not. ui%game%over) call ui%pause_action%trigger()
                return
            case (Qt_Key_Return, Qt_Key_Enter)
                if (ui%game%over) call start_game(ui)
                return
            end select
            action = key_action(event%key())
            if (action /= 0) call ui%game%press(action)
        end select
    end subroutine on_key_press

    !> Releasing a key stops its repeat (sideways moves, soft drop).
    subroutine on_key_release(event, data)
        type(QKeyEvent), intent(in) :: event
        class(*), intent(inout), optional :: data
        integer :: action
        select type (ui => data)
        type is (ui_t)
            if (event%isAutoRepeat()) return
            action = key_action(event%key())
            if (action /= 0) call ui%game%release(action)
        end select
    end subroutine on_key_release

    !> Keys released while another window has focus never arrive: forget held keys.
    subroutine on_focus_out(reason, data)
        integer, intent(in) :: reason
        class(*), intent(inout), optional :: data
        integer :: a
        select type (ui => data)
        type is (ui_t)
            if (reason < 0) return
            do a = ACT_LEFT, ACT_HOLD
                call ui%game%release(a)
            end do
        end select
    end subroutine on_focus_out

    !> Game > New Game.
    subroutine on_new_game(data)
        class(*), intent(inout), optional :: data
        select type (ui => data)
        type is (ui_t)
            call start_game(ui)
            call ui%canvas%setFocus()
        end select
    end subroutine on_new_game

    !> Game > Pause.
    subroutine on_pause(checked, data)
        logical, intent(in) :: checked
        class(*), intent(inout), optional :: data
        select type (ui => data)
        type is (ui_t)
            if (ui%game%over .and. checked) then
                call ui%pause_action%setChecked(.false.)
                return
            end if
            call ui%game%set_paused(checked)
            ui%last_clock = -1
            call ui%canvas%update()
        end select
    end subroutine on_pause

    !> Game > Quit.
    subroutine on_quit(data)
        class(*), intent(inout), optional :: data
        call QApplication_quit()
    end subroutine on_quit

    !> Help > Controls.
    subroutine on_controls(data)
        class(*), intent(inout), optional :: data
        integer :: button
        logical :: was_paused
        select type (ui => data)
        type is (ui_t)
            was_paused = ui%game%paused
            if (.not. was_paused) call ui%pause_action%setChecked(.true.)
            button = QMessageBox_information('Controls', &
                'Left / Right:  move'//new_line('a')// &
                'Down:  soft drop'//new_line('a')// &
                'Space:  hard drop'//new_line('a')// &
                'Up or X:  rotate clockwise'//new_line('a')// &
                'Z:  rotate counterclockwise'//new_line('a')// &
                'C or Shift:  hold'//new_line('a')// &
                'P or Esc:  pause'//new_line('a')// &
                'Enter:  new game (after game over)', parent=ui%window)
            if (.not. was_paused) call ui%pause_action%setChecked(.false.)
            call ui%canvas%setFocus()
        end select
    end subroutine on_controls

    ! ---- drawing

    !> Draw the well, the pieces, the side panel and any overlay.
    subroutine on_paint(painter, data)
        type(QPainter), intent(inout) :: painter
        class(*), intent(inout), optional :: data
        real(dp) :: cell, ox, oy, bx, by, px, w, h
        integer :: i, j, cx(4), cy(4), gy
        type(game_t) :: g
        select type (ui => data)
        type is (ui_t)
            g = ui%game
            w = painter%deviceWidth()
            h = painter%deviceHeight()
            cell = real(floor(min(w / layout_cols, h / layout_rows)), dp)
            ox = (w - cell * layout_cols) / 2
            oy = (h - cell * layout_rows) / 2
            bx = ox + cell                         ! the well's top-left corner
            by = oy + cell
            px = bx + (board_width + 1) * cell     ! the side panel's left edge

            call painter%setRenderHint(QPainter_Antialiasing)
            call painter%fillRect(0.0_dp, 0.0_dp, w, h, bg_color)

            ! the well, with a faint grid
            call painter%fillRect(bx, by, board_width * cell, visible_rows * cell, well_color)
            call painter%setPen(QPen(grid_color, 1.0_dp))
            do i = 1, board_width - 1
                call painter%drawLine(bx + i * cell, by, bx + i * cell, by + visible_rows * cell)
            end do
            do j = 1, visible_rows - 1
                call painter%drawLine(bx, by + j * cell, bx + board_width * cell, by + j * cell)
            end do
            call painter%setPen(QPen(frame_color, 2.0_dp))
            call painter%setBrush(QBrush(style=Qt_NoBrush))
            call painter%drawRect(bx - 1, by - 1, board_width * cell + 2, visible_rows * cell + 2)

            ! locked cells
            do j = hidden_rows + 1, board_height
                do i = 1, board_width
                    if (g%board(i, j) /= 0) &
                        call draw_block(painter, bx + (i - 1) * cell, row_y(j), cell, piece_colors(g%board(i, j)))
                end do
            end do

            ! completed rows flash before they disappear
            if (g%clearing) then
                do j = hidden_rows + 1, board_height
                    if (g%cleared_rows(j)) call painter%fillRect(bx, row_y(j), board_width * cell, cell, &
                        QColor(255, 255, 255, nint(230 * g%clear_timer / clear_delay)))
                end do
            end if

            ! the ghost (where the piece would land) and the falling piece
            if (g%kind /= 0 .and. .not. g%over) then
                gy = g%ghost_y()
                call piece_cells(g%kind, g%rot, g%x, gy, cx, cy)
                do i = 1, 4
                    if (cy(i) > hidden_rows) call draw_ghost(painter, bx + (cx(i) - 1) * cell, row_y(cy(i)), cell, &
                                                             piece_colors(g%kind))
                end do
                call piece_cells(g%kind, g%rot, g%x, g%y, cx, cy)
                do i = 1, 4
                    if (cy(i) > hidden_rows) call draw_block(painter, bx + (cx(i) - 1) * cell, row_y(cy(i)), cell, &
                                                             piece_colors(g%kind))
                end do
            end if

            call draw_panel(painter, ui, px, by, cell)

            ! messages over the well
            if (ui%banner_time > 0.0 .and. .not. g%over) then
                call painter%setFont(QFont(pointSize=0.7_dp * cell, bold=.true.))
                call painter%setPen(QColor(accent_color%r, accent_color%g, accent_color%b, &
                                           nint(255 * min(1.0, ui%banner_time / 400.0))))
                call painter%drawText(bx, by + 3 * cell, board_width * cell, 2 * cell, Qt_AlignCenter, trim(ui%banner))
            end if
            if (g%over) then
                call draw_overlay(painter, bx, by, cell, 'GAME OVER', 'Press Enter to play again')
            else if (g%paused) then
                call draw_overlay(painter, bx, by, cell, 'PAUSED', 'Press P to resume')
            end if
        end select

    contains

        !> Pixel y of the top of board row `j`.
        real(dp) function row_y(j)
            integer, intent(in) :: j
            row_y = by + (j - hidden_rows - 1) * cell
        end function row_y

    end subroutine on_paint

    !> One cell of a piece: a rounded tile with a lighter top edge.
    subroutine draw_block(painter, x, y, s, color)
        type(QPainter), intent(inout) :: painter
        real(dp), intent(in) :: x, y, s
        type(QColor), intent(in) :: color
        real(dp) :: inset, r
        inset = max(1.0_dp, s / 16)
        r = s / 6
        call painter%setPen(QPen(shade(color, 0.6_dp), 1.0_dp))
        call painter%setBrush(color)
        call painter%drawRoundedRect(x + inset, y + inset, s - 2 * inset, s - 2 * inset, r, r)
        call painter%setPen(QPen(style=Qt_NoPen))
        call painter%setBrush(QColor(255, 255, 255, 70))
        call painter%drawRoundedRect(x + 2 * inset, y + 2 * inset, s - 4 * inset, s / 4, r / 2, r / 2)
    end subroutine draw_block

    !> One cell of the landing preview: an outline.
    subroutine draw_ghost(painter, x, y, s, color)
        type(QPainter), intent(inout) :: painter
        real(dp), intent(in) :: x, y, s
        type(QColor), intent(in) :: color
        real(dp) :: inset
        inset = max(2.0_dp, s / 8)
        call painter%setPen(QPen(QColor(color%r, color%g, color%b, 150), max(1.0_dp, s / 14)))
        call painter%setBrush(QColor(color%r, color%g, color%b, 28))
        call painter%drawRoundedRect(x + inset, y + inset, s - 2 * inset, s - 2 * inset, s / 8, s / 8)
    end subroutine draw_ghost

    !> `color` scaled towards black by `f` (0..1).
    pure type(QColor) function shade(color, f)
        type(QColor), intent(in) :: color
        real(dp), intent(in) :: f
        shade = QColor(nint(color%r * f), nint(color%g * f), nint(color%b * f), color%a)
    end function shade

    !> A piece of `kind` centered in the box (x, y, w, h), drawn with cells of size `s`.
    subroutine draw_piece_in_box(painter, kind, x, y, w, h, s, color)
        type(QPainter), intent(inout) :: painter
        integer, intent(in) :: kind
        real(dp), intent(in) :: x, y, w, h, s
        type(QColor), intent(in) :: color
        integer :: cx(4), cy(4), i
        real(dp) :: x0, y0
        call piece_cells(kind, 0, 0, 0, cx, cy)
        x0 = x + (w - (maxval(cx) - minval(cx) + 1) * s) / 2 - minval(cx) * s
        y0 = y + (h - (maxval(cy) - minval(cy) + 1) * s) / 2 - minval(cy) * s
        do i = 1, 4
            call draw_block(painter, x0 + cx(i) * s, y0 + cy(i) * s, s, color)
        end do
    end subroutine draw_piece_in_box

    !> Next pieces, held piece and the numbers.
    subroutine draw_panel(painter, ui, x, y, cell)
        type(QPainter), intent(inout) :: painter
        type(ui_t), intent(in) :: ui
        real(dp), intent(in) :: x, y, cell
        real(dp) :: yy, w
        integer :: i
        type(QColor) :: c
        w = panel_cols * cell

        call section_title(painter, x, y, w, cell, 'NEXT')
        yy = y + cell
        call panel_box(painter, x, yy, w, 6.5_dp * cell, cell)
        if (.not. ui%game%over) then
            call draw_piece_in_box(painter, ui%game%queue(1), x, yy + 0.25_dp * cell, w, 2.5_dp * cell, &
                                   0.8_dp * cell, piece_colors(ui%game%queue(1)))
            do i = 2, preview_count
                call draw_piece_in_box(painter, ui%game%queue(i), x, yy + (0.75_dp + 1.85_dp * (i - 1)) * cell, w, &
                                       1.6_dp * cell, 0.55_dp * cell, piece_colors(ui%game%queue(i)))
            end do
        end if

        yy = yy + 7.25_dp * cell
        call section_title(painter, x, yy, w, cell, 'HOLD')
        yy = yy + cell
        call panel_box(painter, x, yy, w, 2.75_dp * cell, cell)
        if (ui%game%hold /= 0) then
            c = piece_colors(ui%game%hold)
            if (ui%game%hold_used) c = QColor(90, 94, 110)
            call draw_piece_in_box(painter, ui%game%hold, x, yy, w, 2.75_dp * cell, 0.8_dp * cell, c)
        end if

        yy = yy + 3.5_dp * cell
        call stat(painter, x, yy, w, cell, 'SCORE', ui%game%score)
        call stat(painter, x, yy + 1.75_dp * cell, w / 2, cell, 'LEVEL', ui%game%level)
        call stat(painter, x + w / 2, yy + 1.75_dp * cell, w / 2, cell, 'LINES', ui%game%lines)
        call stat(painter, x, yy + 3.5_dp * cell, w, cell, 'BEST', max(ui%best, ui%game%score))
    end subroutine draw_panel

    !> A small heading.
    subroutine section_title(painter, x, y, w, cell, text)
        type(QPainter), intent(inout) :: painter
        real(dp), intent(in) :: x, y, w, cell
        character(len=*), intent(in) :: text
        call painter%setFont(QFont(pointSize=0.42_dp * cell, bold=.true.))
        call painter%setPen(dim_text_color)
        call painter%drawText(x, y, w, cell, ior(Qt_AlignLeft, Qt_AlignVCenter), text)
    end subroutine section_title

    !> A rounded panel background.
    subroutine panel_box(painter, x, y, w, h, cell)
        type(QPainter), intent(inout) :: painter
        real(dp), intent(in) :: x, y, w, h, cell
        call painter%setPen(QPen(grid_color, 1.0_dp))
        call painter%setBrush(well_color)
        call painter%drawRoundedRect(x, y, w, h, cell / 4, cell / 4)
    end subroutine panel_box

    !> A label with a number under it.
    subroutine stat(painter, x, y, w, cell, label, value)
        type(QPainter), intent(inout) :: painter
        real(dp), intent(in) :: x, y, w, cell
        character(len=*), intent(in) :: label
        integer, intent(in) :: value
        character(len=16) :: text
        call section_title(painter, x, y, w, 0.8_dp * cell, label)
        write(text, '(I0)') value
        call painter%setFont(QFont(pointSize=0.6_dp * cell, bold=.true.))
        call painter%setPen(text_color)
        call painter%drawText(x, y + 0.7_dp * cell, w, cell, ior(Qt_AlignLeft, Qt_AlignVCenter), trim(text))
    end subroutine stat

    !> Dim the well and show a title and a hint.
    subroutine draw_overlay(painter, bx, by, cell, title, hint)
        type(QPainter), intent(inout) :: painter
        real(dp), intent(in) :: bx, by, cell
        character(len=*), intent(in) :: title, hint
        call painter%fillRect(bx, by, board_width * cell, visible_rows * cell, QColor(10, 11, 18, 190))
        call painter%setFont(QFont(pointSize=0.9_dp * cell, bold=.true.))
        call painter%setPen(text_color)
        call painter%drawText(bx, by + 8 * cell, board_width * cell, 2 * cell, Qt_AlignCenter, title)
        call painter%setFont(QFont(pointSize=0.42_dp * cell))
        call painter%setPen(dim_text_color)
        call painter%drawText(bx, by + 10 * cell, board_width * cell, cell, Qt_AlignCenter, hint)
    end subroutine draw_overlay

    ! ---- screenshot mode

    !> Play a fixed opening one step per frame, then save the window and quit.
    subroutine play_script(ui)
        type(ui_t), intent(inout) :: ui
        type(QPixmap) :: pix
        integer, parameter :: nmoves = 9
        ! per piece: sideways shift and rotations, then a hard drop
        integer, parameter :: shift(nmoves) = [-4, 3, -1, 4, -3, 0, 2, -4, 1]
        integer, parameter :: turns(nmoves) = [0, 0, 1, 1, 0, 2, 0, 1, 3]
        integer :: k, i
        logical :: ok
        ui%script_step = ui%script_step + 1
        if (mod(ui%script_step, 4) /= 0) return
        k = ui%script_step / 4
        if (k <= nmoves) then
            if (ui%game%kind == 0) return
            do i = 1, turns(k)
                call ui%game%press(ACT_ROTATE_CW)
                call ui%game%release(ACT_ROTATE_CW)
            end do
            do i = 1, abs(shift(k))
                call ui%game%press(merge(ACT_LEFT, ACT_RIGHT, shift(k) < 0))
                call ui%game%release(merge(ACT_LEFT, ACT_RIGHT, shift(k) < 0))
            end do
            if (k == 3) then
                call ui%game%press(ACT_HOLD)
                call ui%game%release(ACT_HOLD)
            end if
            call ui%game%press(ACT_HARD_DROP)
            call ui%game%release(ACT_HARD_DROP)
        else if (k == nmoves + 6) then
            call ui%canvas%update()
            pix = ui%window%grab()
            ok = pix%save(ui%screenshot)
            call pix%delete()
            if (.not. ok) write(*, '(A)') 'could not save '//ui%screenshot
            call QApplication_quit()
        end if
    end subroutine play_script

end module fetris_ui

!> Fetris: a falling-block puzzle game written in Fortran with qt-fortran.
!>
!> `fetris --screenshot file.png` plays a short scripted opening, saves an image of
!> the window and exits.
program fetris

    use qt
    use fetris_ui
    implicit none

    type(QApplication) :: app
    type(ui_t), target :: ui
    character(len=1024) :: arg
    integer :: ierr

    app = QApplication()
    call QApplication_setOrganizationName('fetris')
    call QApplication_setApplicationName('fetris')

    call get_command_argument(1, arg)
    if (arg == '--screenshot') then
        call get_command_argument(2, arg)
        ui%screenshot = trim(arg)
    end if

    call setup_ui(ui)
    ierr = app%exec()

end program fetris
