! Les mouvements du pont : décharger le train dans la halle, ou charger le train.
! Chaque mouvement fait deux trajets : à vide jusqu'à la prise, en charge jusqu'à la dépose.
! Le résultat sort en JSON, mouvement par mouvement.
module planner
  use kinds, only: dp
  use hall, only: hall_t
  use stock
  use const
  use astar, only: find_path, time_between, turn_time
  use json, only: num
  implicit none
  private
  public :: plan_unload, plan_load, plan_move, plan_single, print_layout

contains

  ! Couche dont l'altitude vaut z.
  pure function layer(h, z) result(k)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: z
    integer :: k
    k = min(h%nz, max(1, nint(z/h%step) + 1))
  end function layer

  ! Case du crochet posé sur ce qu'il y a en (x, y) ; à 1 m si le sol est nu.
  function hook_on(h, x, y) result(c)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: x, y
    integer :: c(3)

    c = h%cell(x, y, 0.0_dp)
    c(3) = layer(h, max(1.0_dp, h%height(c(1), c(2))))
  end function hook_on

  ! Décharge chaque wagon plein vers l'emplacement le plus rapide à atteindre.
  subroutine plan_unload(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer  :: w, s, best, crane(3), moves
    real(dp) :: cost, best_cost
    logical  :: ok

    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    do w = 1, wagon_count
      if (.not. st%train .or. st%wagon(w) == 0) cycle
      ! Le temps à plat depuis le wagon, plus une pénalité par bobine déjà empilée.
      best = 0
      best_cost = huge(1.0_dp)
      do s = 1, slot_count
        if (.not. can_stack(st, s, st%wagon(w))) cycle
        cost = max(abs(slot_x(s) - wagon_x(w))/speed(1), abs(slot_y(s) - wagon_y())/speed(2)) + stack_penalty*st%count_in(s)
        if (cost < best_cost) then
          best_cost = cost
          best = s
        end if
      end do
      if (best == 0) cycle                      ! aucune place pour cette bobine : on essaie la suivante
      call move(h, st, speed, crane, 'wagon', w, 'slot', best, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', ']}'
  end subroutine plan_unload

  ! Charge chaque wagon vide avec la plus ancienne des bobines du dessus des piles.
  subroutine plan_load(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer :: w, s, best, crane(3), moves
    logical :: ok

    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    do w = 1, wagon_count
      if (.not. st%train .or. st%wagon(w) /= 0) cycle
      best = 0
      do s = 1, slot_count
        if (st%top_of(s) == 0) cycle
        if (best == 0) then
          best = s
        else if (st%top_of(s) < st%top_of(best)) then
          best = s
        end if
      end do
      if (best == 0) exit                       ! la halle est vide
      call move(h, st, speed, crane, 'slot', best, 'wagon', w, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', ']}'
  end subroutine plan_load

  ! Un mouvement choisi à la main : telle bobine, de telle place vers telle place.
  subroutine plan_move(h, st, speed, from_kind, from, to_kind, to)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in)     :: speed(3)
    character(*), intent(in) :: from_kind, to_kind
    integer, intent(in)      :: from, to
    integer :: crane(3), moves
    logical :: ok

    if (.not. holds_coil(st, from_kind, from)) then
      print '(a)', '{"ok":false,"reason":"Aucune bobine a prendre a cet endroit."}'
      return
    end if
    if (.not. has_room(st, to_kind, to) .or. (from_kind == to_kind .and. from == to)) then
      print '(a)', '{"ok":false,"reason":"Impossible de poser la bobine a cet endroit."}'
      return
    end if
    if (to_kind == 'slot') then
      if (.not. can_stack(st, to, coil_at(st, from_kind, from))) then
        print '(a)', '{"ok":false,"reason":"Une bobine plus grosse ne se pose pas sur une plus petite."}'
        return
      end if
    end if
    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    call move(h, st, speed, crane, from_kind, from, to_kind, to, moves, ok)
    print '(a)', ']}'
  end subroutine plan_move

  ! La bobine accessible à cette place (son code), 0 s'il n'y en a pas.
  pure function coil_at(st, kind, index) result(code)
    type(stock_t), intent(in) :: st
    character(*), intent(in)  :: kind
    integer, intent(in)       :: index
    integer :: code

    if (kind == 'wagon') then
      code = st%wagon(index)
    else
      code = st%top_of(index)
    end if
  end function coil_at

  ! Peut-on poser cette bobine sur l'emplacement s ? Il faut de la place,
  ! et la bobine du dessus ne doit pas être plus petite que celle qu'on pose.
  pure function can_stack(st, s, code) result(yes)
    type(stock_t), intent(in) :: st
    integer, intent(in)       :: s, code
    logical :: yes

    yes = st%count_in(s) < levels
    if (yes .and. st%count_in(s) > 0) yes = size_of(st%top_of(s)) >= size_of(code)
  end function can_stack

  ! Y a-t-il une bobine accessible à cette place ?
  pure function holds_coil(st, kind, index) result(yes)
    type(stock_t), intent(in) :: st
    character(*), intent(in)  :: kind
    integer, intent(in)       :: index
    logical :: yes

    yes = .false.
    if (kind == 'wagon') then
      if (index >= 1 .and. index <= wagon_count) yes = st%train .and. st%wagon(index) /= 0
    else if (kind == 'slot') then
      if (index >= 1 .and. index <= slot_count) yes = st%count_in(index) > 0
    end if
  end function holds_coil

  ! Peut-on poser une bobine à cette place ?
  pure function has_room(st, kind, index) result(yes)
    type(stock_t), intent(in) :: st
    character(*), intent(in)  :: kind
    integer, intent(in)       :: index
    logical :: yes

    yes = .false.
    if (kind == 'wagon') then
      if (index >= 1 .and. index <= wagon_count) yes = st%train .and. st%wagon(index) == 0
    else if (kind == 'slot') then
      if (index >= 1 .and. index <= slot_count) yes = st%count_in(index) < levels
    end if
  end function has_room

  ! Un seul trajet à vide entre deux points au sol : le clic dans la page.
  subroutine plan_single(h, st, speed, from, to)
    type(hall_t), intent(inout) :: h
    type(stock_t), intent(in)   :: st
    real(dp), intent(in) :: speed(3), from(2), to(2)
    integer, allocatable :: path(:, :)
    integer  :: start(3), goal(3), explored
    real(dp) :: travel_time
    logical  :: found

    call st%fill(h)
    h%margin = empty_margin
    start = hook_on(h, from(1), from(2))
    goal = hook_on(h, to(1), to(2))
    call find_path(h, start, goal, speed, turns_empty(), path, travel_time, explored, found)
    if (.not. found) then
      print '(a)', '{"ok":false,"reason":"Aucun trajet entre ces deux points."}'
      return
    end if
    print '(a)', '{"ok":true,"moves":[{"coil":0,"fromKind":"","from":0,"toKind":"","to":0,'
    print '(a)', '"pickTime":0,"time":'//num(travel_time)//',"points":['
    call print_points(h, path, speed, turns_empty(), 0.0_dp, .true.)
    print '(a)', ']}]}'
  end subroutine plan_single

  ! Un mouvement complet. Met à jour le stock, la carte des hauteurs et la position du pont.
  subroutine move(h, st, speed, crane, from_kind, from, to_kind, to, moves, ok)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in)    :: speed(3)
    integer, intent(inout)  :: crane(3), moves
    character(*), intent(in) :: from_kind, to_kind
    integer, intent(in)     :: from, to
    logical, intent(out)    :: ok
    integer, allocatable :: empty(:, :), loaded(:, :)
    integer  :: pick(3), drop(3), coil, explored
    real(dp) :: empty_time, loaded_time, x1, y1, x2, y2

    call place(from_kind, from, x1, y1)
    call place(to_kind, to, x2, y2)

    ! À vide jusqu'au sommet de la bobine à prendre.
    h%margin = empty_margin
    pick = hook_on(h, x1, y1)
    call find_path(h, crane, pick, speed, turns_empty(), empty, empty_time, explored, ok)
    if (.not. ok) return

    ! La bobine quitte sa place.
    if (from_kind == 'wagon') then
      coil = st%wagon(from)
      st%wagon(from) = 0
    else
      coil = st%top_of(from)
      st%slot(st%count_in(from), from) = 0
    end if
    call st%fill(h)

    ! En charge jusqu'au-dessus de la place de dépose : le crochet s'arrête une bobine plus haut.
    h%margin = empty_margin + height_of(coil)
    drop = h%cell(x2, y2, 0.0_dp)
    drop(3) = layer(h, h%height(drop(1), drop(2)) + height_of(coil))
    call find_path(h, pick, drop, speed, turns_loaded(coil), loaded, loaded_time, explored, ok)
    h%margin = empty_margin
    if (.not. ok) return

    if (to_kind == 'wagon') then
      st%wagon(to) = coil
    else
      st%slot(st%count_in(to) + 1, to) = coil
    end if
    call st%fill(h)
    crane = drop

    if (moves > 0) print '(a)', ','
    moves = moves + 1
    print '(a, i0, a, i0, a, i0, a)', '{"coil":', number_of(coil), ',"fromKind":"'//from_kind//'","from":', from, &
      ',"toKind":"'//to_kind//'","to":', to, ','
    print '(a)', '"pickTime":'//num(empty_time)//',"time":'//num(empty_time + loaded_time)//',"points":['
    call print_points(h, empty, speed, turns_empty(), 0.0_dp, .false.)
    call print_points(h, loaded, speed, turns_loaded(coil), empty_time, .true.)
    print '(a)', ']}'
  end subroutine move

  subroutine place(kind, index, x, y)
    character(*), intent(in) :: kind
    integer, intent(in)   :: index
    real(dp), intent(out) :: x, y

    if (kind == 'wagon') then
      x = wagon_x(index)
      y = wagon_y()
    else
      x = slot_x(index)
      y = slot_y(index)
    end if
  end subroutine place

  ! Coût d'un changement de direction, horizontal puis vertical : à vide, et avec la bobine portée.
  pure function turns_empty() result(t)
    real(dp) :: t(2)
    t = [turn_horizontal_empty, turn_vertical]
  end function turns_empty

  pure function turns_loaded(coil) result(t)
    integer, intent(in) :: coil
    real(dp) :: t(2)
    t = [turn_horizontal_loaded(size_of(coil)), turn_vertical]
  end function turns_loaded

  ! Les cases d'un trajet : x, y, z en mètres et l'instant de passage en secondes.
  ! Le temps perdu à un changement de direction est compté sur le pas qui le suit.
  subroutine print_points(h, path, speed, turn_cost, t0, last)
    type(hall_t), intent(in) :: h
    integer, intent(in)  :: path(:, :)
    real(dp), intent(in) :: speed(3), turn_cost(2), t0
    logical, intent(in)  :: last
    real(dp) :: t
    integer  :: n

    t = t0
    do n = 1, size(path, 2)
      if (n > 1) t = t + time_between(h, path(:, n - 1), path(:, n), speed)
      if (n > 2) t = t + turn_time(path(:, n - 1) - path(:, n - 2), path(:, n) - path(:, n - 1), turn_cost)
      print '(a)', '['//num((path(1, n) - 0.5_dp)*h%step)//','//num((path(2, n) - 0.5_dp)*h%step)//',' &
        //num(h%altitude(path(3, n)))//','//num(t)//']'//merge(' ', ',', last .and. n == size(path, 2))
    end do
  end subroutine print_points

  ! La géométrie fixe, pour que la page dessine la halle.
  subroutine print_layout(h, speed)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: speed(3)
    integer :: n

    print '(a)', '{"length":'//num(h%nx*h%step)//',"width":'//num(h%ny*h%step)//',"top":'//num(h%altitude(h%nz))//','
    print '(a)', '"speed":['//num(speed(1))//','//num(speed(2))//','//num(speed(3))//'],'
    print '(a, i0, a)', '"levels":', levels, ',"coilSize":'//num(coil_size)//','
    print '(a)', '"coilHeights":['//num(coil_heights(1))//','//num(coil_heights(2))//','//num(coil_heights(3))//'],'
    print '(a)', '"coilDiameters":['//num(coil_diameters(1))//','//num(coil_diameters(2))//','//num(coil_diameters(3))//'],'
    print '(a)', '"wagonHeight":'//num(wagon_height)//',"wagonLength":'//num(wagon_length)//',"wagonWidth":'//num(wagon_width)//','
    print '(a)', '"slots":['
    do n = 1, slot_count
      print '(a)', '['//num(slot_x(n))//','//num(slot_y(n))//']'//merge(',', ' ', n < slot_count)
    end do
    print '(a)', '],"wagons":['
    do n = 1, wagon_count
      print '(a)', '['//num(wagon_x(n))//','//num(wagon_y())//']'//merge(',', ' ', n < wagon_count)
    end do
    print '(a)', ']}'
  end subroutine print_layout

end module planner
