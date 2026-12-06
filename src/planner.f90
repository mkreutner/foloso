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
  public :: plan_unload, plan_load, plan_prepare, plan_move, plan_single, print_layout

  ! Les sortes de places en halle. Les deux premières forment le stock, dans l'ordre où on les essaie.
  character(6), parameter :: hall_kinds(3) = ['cradle', 'saddle', 'post  ']
  integer, parameter :: storage_kinds = 2

contains

  ! Couche la plus basse dont l'altitude atteint z.
  pure function layer(h, z) result(k)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: z
    integer :: k
    k = min(h%nz, max(1, ceiling(z/h%step - 1.0e-9_dp) + 1))
  end function layer

  ! Case du crochet posé sur ce qu'il y a en (x, y) ; à 1 m si le sol est nu.
  function hook_on(h, x, y) result(c)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: x, y
    integer :: c(3)

    c = h%cell(x, y, 0.0_dp)
    c(3) = layer(h, max(1.0_dp, h%height(c(1), c(2))))
  end function hook_on

  ! Nombre de places d'une sorte.
  pure function count_of(kind) result(n)
    character(*), intent(in) :: kind
    integer :: n
    select case (kind)
    case ('cradle')
      n = cradle_count
    case ('saddle')
      n = saddle_count
    case default
      n = post_count
    end select
  end function count_of

  ! Zone d'une place en halle.
  pure function zone_of(kind, index) result(z)
    character(*), intent(in) :: kind
    integer, intent(in) :: index
    integer :: z
    if (kind == 'cradle') then
      z = cradle_zone(index)
    else
      z = saddle_zone(index)
    end if
  end function zone_of

  ! La meilleure place de stock pour une bobine qui part du point (x0, y0).
  ! L'ordre de préférence :
  !   1. un berceau d'une zone de sa taille ;
  !   2. un creux d'une telle zone ;
  !   3. une zone prévue pour plus gros, berceau puis creux.
  ! À préférence égale, la place la plus rapide à atteindre. "index" vaut 0 s'il n'y a aucune place.
  subroutine best_storage(st, code, x0, y0, speed, kind, index)
    type(stock_t), intent(in) :: st
    integer, intent(in)   :: code
    real(dp), intent(in)  :: x0, y0, speed(3)
    integer, intent(out)  :: kind, index
    integer  :: k, i, rank, best_rank
    real(dp) :: x, y, cost, best_cost

    kind = 0
    index = 0
    best_rank = huge(1)
    best_cost = huge(1.0_dp)
    do k = 1, storage_kinds
      do i = 1, count_of(trim(hall_kinds(k)))
        if (len(st%put_refusal(trim(hall_kinds(k)), i, code)) > 0) cycle
        rank = 2*(zones(zone_of(trim(hall_kinds(k)), i))%size - size_of(code)) + k
        call place_xy(trim(hall_kinds(k)), i, x, y)
        cost = max(abs(x - x0)/speed(1), abs(y - y0)/speed(2))
        if (rank < best_rank .or. (rank == best_rank .and. cost < best_cost)) then
          best_rank = rank
          best_cost = cost
          kind = k
          index = i
        end if
      end do
    end do
  end subroutine best_storage

  ! La plus ancienne bobine (le plus petit numéro) qu'on peut prendre et qui est dans l'état voulu,
  ! parmi les "last" premières sortes de places. "index" vaut 0 s'il n'y en a pas.
  subroutine oldest_coil(st, status, last, kind, index)
    type(stock_t), intent(in) :: st
    integer, intent(in)  :: status, last
    integer, intent(out) :: kind, index
    integer :: k, i, code, oldest

    kind = 0
    index = 0
    oldest = huge(1)
    do k = 1, last
      do i = 1, count_of(trim(hall_kinds(k)))
        if (len(st%take_refusal(trim(hall_kinds(k)), i)) > 0) cycle
        code = st%coil_at(trim(hall_kinds(k)), i)
        if (status_of(code) /= status .or. number_of(code) >= oldest) cycle
        oldest = number_of(code)
        kind = k
        index = i
      end do
    end do
  end subroutine oldest_coil

  ! Le premier poste libre d'une sorte (strapping ou packing), 0 s'il n'y en a pas.
  pure function free_post(st, kind) result(index)
    type(stock_t), intent(in) :: st
    character(*), intent(in)  :: kind
    integer :: index, i

    index = 0
    do i = 1, post_count
      if (posts(i)%kind == kind .and. st%post(i) == 0 .and. .not. st%is_closed(posts(i)%x, posts(i)%y)) then
        index = i
        return
      end if
    end do
  end function free_post

  ! Décharge chaque wagon plein vers la meilleure place de stock.
  subroutine plan_unload(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer :: w, kind, best, crane(3), moves
    logical :: ok

    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    do w = 1, wagon_count
      if (.not. st%train .or. st%wagon(w) == 0) cycle
      call best_storage(st, st%wagon(w), wagon_x(w), wagon_y(), speed, kind, best)
      if (best == 0) cycle                      ! aucune place pour cette bobine : on essaie la suivante
      call move(h, st, speed, crane, 'wagon', w, trim(hall_kinds(kind)), best, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', ']}'
  end subroutine plan_unload

  ! Charge chaque wagon vide avec la plus ancienne des bobines emballées qu'on peut prendre,
  ! en stock ou sur un poste. Une bobine qui en porte une autre n'est pas prenable.
  subroutine plan_load(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer :: w, kind, best, crane(3), moves
    logical :: ok

    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    do w = 1, wagon_count
      if (.not. st%train .or. st%wagon(w) /= 0) cycle
      call oldest_coil(st, status_packed, size(hall_kinds), kind, best)
      if (best == 0) exit                       ! plus aucune bobine emballée à prendre
      call move(h, st, speed, crane, trim(hall_kinds(kind)), best, 'wagon', w, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', ']}'
  end subroutine plan_load

  ! Prépare des bobines pour le départ, en trois temps :
  !   1. les plus anciennes bobines brutes du stock vont au cerclage, tant qu'il reste un poste libre ;
  !   2. les bobines cerclées des postes vont à l'emballage ;
  !   3. les bobines emballées des postes retournent en stock.
  subroutine plan_prepare(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer :: i, kind, from, to, crane(3), moves
    logical :: ok

    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    ok = .true.
    print '(a)', '{"ok":true,"moves":['
    do while (ok)
      to = free_post(st, 'strapping')
      call oldest_coil(st, status_raw, storage_kinds, kind, from)
      if (to == 0 .or. from == 0) exit
      call move(h, st, speed, crane, trim(hall_kinds(kind)), from, 'post', to, moves, ok)
    end do
    do i = 1, post_count
      if (.not. ok) exit
      if (posts(i)%kind /= 'strapping' .or. len(st%take_refusal('post', i)) > 0) cycle
      to = free_post(st, 'packing')
      if (to == 0) exit
      call move(h, st, speed, crane, 'post', i, 'post', to, moves, ok)
    end do
    do i = 1, post_count
      if (.not. ok) exit
      if (posts(i)%kind /= 'packing' .or. len(st%take_refusal('post', i)) > 0) cycle
      call best_storage(st, st%post(i), posts(i)%x, posts(i)%y, speed, kind, to)
      if (to == 0) cycle                        ! le stock est plein : la bobine reste sur son poste
      call move(h, st, speed, crane, 'post', i, trim(hall_kinds(kind)), to, moves, ok)
    end do
    print '(a)', ']}'
  end subroutine plan_prepare

  ! Un mouvement choisi à la main : telle bobine, de telle place vers telle place.
  subroutine plan_move(h, st, speed, from_kind, from, to_kind, to)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in)     :: speed(3)
    character(*), intent(in) :: from_kind, to_kind
    integer, intent(in)      :: from, to
    type(stock_t) :: after
    character(:), allocatable :: reason
    integer :: crane(3), moves, coil
    logical :: ok

    reason = st%take_refusal(from_kind, from)
    if (len(reason) == 0 .and. from_kind == to_kind .and. from == to) reason = 'La bobine est deja a cette place.'
    if (len(reason) == 0) then
      ! On juge la dépose dans la halle telle qu'elle sera une fois la bobine prise.
      after = st
      call after%take(from_kind, from, coil)
      reason = after%put_refusal(to_kind, to, coil)
    end if
    if (len(reason) > 0) then
      print '(a)', '{"ok":false,"reason":"'//reason//'"}'
      return
    end if
    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    call move(h, st, speed, crane, from_kind, from, to_kind, to, moves, ok)
    print '(a)', ']}'
  end subroutine plan_move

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

    call place_xy(from_kind, from, x1, y1)
    call place_xy(to_kind, to, x2, y2)
    coil = st%coil_at(from_kind, from)

    ! À vide jusqu'au sommet de la bobine à prendre.
    h%margin = empty_margin
    pick = h%cell(x1, y1, 0.0_dp)
    pick(3) = layer(h, rest_top(from_kind, from, coil))
    call find_path(h, crane, pick, speed, turns_empty(), empty, empty_time, explored, ok)
    if (.not. ok) return

    ! La bobine quitte sa place.
    call st%take(from_kind, from, coil)
    call st%fill(h)

    ! En charge jusqu'à la place de dépose. Le crochet tient le sommet de la bobine :
    ! il s'arrête à l'altitude qu'aura ce sommet une fois la bobine posée.
    ! La garde grandit du diamètre de la bobine, qui pend sous le crochet.
    h%margin = empty_margin + diameter_of(coil)
    drop = h%cell(x2, y2, 0.0_dp)
    drop(3) = layer(h, rest_top(to_kind, to, coil))
    call find_path(h, pick, drop, speed, turns_loaded(coil), loaded, loaded_time, explored, ok)
    h%margin = empty_margin
    if (.not. ok) return

    call st%put(to_kind, to, coil)
    call st%fill(h)
    crane = drop

    if (moves > 0) print '(a)', ','
    moves = moves + 1
    ! "status" est l'état de la bobine une fois posée : 0 brute, 1 cerclée, 2 emballée.
    print '(a, 4(i0, a))', '{"coil":', number_of(coil), ',"fromKind":"'//from_kind//'","from":', from, &
      ',"toKind":"'//to_kind//'","to":', to, ',"status":', status_of(st%coil_at(to_kind, to)), ','
    print '(a)', '"pickTime":'//num(empty_time)//',"time":'//num(empty_time + loaded_time)//',"points":['
    call print_points(h, empty, speed, turns_empty(), 0.0_dp, .false.)
    call print_points(h, loaded, speed, turns_loaded(coil), empty_time, .true.)
    print '(a)', ']}'
  end subroutine move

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

  ! La géométrie fixe, pour que le serveur et la page connaissent la halle.
  !   zones   : nom, taille, début et fin en X, pas, première rangée en Y, rangées, colonnes
  !   cradles : par berceau, x, y, zone, rangée, colonne
  !   saddles : par creux, x, y, zone, rangée, colonne (entre les berceaux colonne et colonne + 1)
  !   areas   : les autres zones (cerclage, emballage, vérification, camions)
  !   posts   : par poste, x, y et sa sorte (strapping, packing ou check)
  !   doors   : les portes
  subroutine print_layout(h, speed)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: speed(3)
    integer :: n

    print '(a)', '{"length":'//num(h%nx*h%step)//',"width":'//num(h%ny*h%step)//',"top":'//num(h%altitude(h%nz))//','
    print '(a)', '"speed":['//num(speed(1))//','//num(speed(2))//','//num(speed(3))//'],'
    print '(a)', '"coilWidth":'//num(coil_width)//','
    print '(a)', '"coilDiameters":['//num(coil_diameters(1))//','//num(coil_diameters(2))//','//num(coil_diameters(3))//'],'
    print '(a)', '"wagonHeight":'//num(wagon_height)//',"wagonLength":'//num(wagon_length)//',"wagonWidth":'//num(wagon_width)//','
    print '(a)', '"rowPitch":'//num(row_pitch)//','
    print '(a)', '"zones":['
    do n = 1, zone_count
      print '(a, 3(i0, a))', '{"name":"'//trim(zones(n)%name)//'","size":', zones(n)%size, ',"start":'//num(zones(n)%x) &
        //',"end":'//num(zones(n)%x + zones(n)%columns*zone_pitch(n))//',"pitch":'//num(zone_pitch(n)) &
        //',"y":'//num(zones(n)%y)//',"rows":', zones(n)%rows, ',"columns":', zones(n)%columns, &
        '}'//merge(',', ' ', n < zone_count)
    end do
    print '(a)', '],"areas":['
    do n = 1, size(areas)
      print '(a)', '{"kind":"'//trim(areas(n)%kind)//'","name":"'//trim(areas(n)%name)//'","x1":'//num(areas(n)%x1) &
        //',"y1":'//num(areas(n)%y1)//',"x2":'//num(areas(n)%x2)//',"y2":'//num(areas(n)%y2)//'}' &
        //merge(',', ' ', n < size(areas))
    end do
    print '(a)', '],"posts":['
    do n = 1, post_count
      print '(a)', '['//num(posts(n)%x)//','//num(posts(n)%y)//',"'//trim(posts(n)%kind)//'"]'//merge(',', ' ', n < post_count)
    end do
    print '(a)', '],"doors":['
    do n = 1, size(doors)
      print '(a)', '{"name":"'//trim(doors(n)%name)//'","x":'//num(doors(n)%x)//',"y":'//num(doors(n)%y) &
        //',"width":'//num(doors(n)%width)//'}'//merge(',', ' ', n < size(doors))
    end do
    print '(a)', '],"cradles":['
    do n = 1, cradle_count
      print '(a, 3(i0, a))', '['//num(cradle_x(n))//','//num(cradle_y(n))//',', cradle_zone(n), ',', cradle_row(n), ',', &
        cradle_column(n), ']'//merge(',', ' ', n < cradle_count)
    end do
    print '(a)', '],"saddles":['
    do n = 1, saddle_count
      print '(a, 3(i0, a))', '['//num(saddle_x(n))//','//num(saddle_y(n))//',', saddle_zone(n), ',', saddle_row(n), ',', &
        saddle_column(n), ']'//merge(',', ' ', n < saddle_count)
    end do
    print '(a)', '],"wagons":['
    do n = 1, wagon_count
      print '(a)', '['//num(wagon_x(n))//','//num(wagon_y())//']'//merge(',', ' ', n < wagon_count)
    end do
    print '(a)', ']}'
  end subroutine print_layout

end module planner
