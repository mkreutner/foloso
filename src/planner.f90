! Les mouvements du pont : décharger le train dans la halle, ou charger le train.
! Chaque mouvement fait deux trajets : à vide jusqu'à la prise, en charge jusqu'à la dépose.
! Le résultat sort en JSON, mouvement par mouvement.
module planner
  use kinds, only: dp
  use hall, only: hall_t
  use stock
  use const
  use site
  use astar, only: find_path, time_between, turn_time
  use json, only: num
  implicit none
  private
  public :: plan_check, plan_fall, plan_unload, plan_load, plan_truck, plan_prepare, plan_clear, plan_move, &
            plan_single, plan_park, print_layout

  ! Les sortes de places en halle. Les deux premières forment le stock, dans l'ordre où on les essaie.
  ! 'floor' : les bobines tombées du pont. On les y reprend, on n'y pose jamais rien.
  character(6), parameter :: hall_kinds(4) = ['cradle', 'saddle', 'post  ', 'floor ']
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
    case ('floor')
      n = floor_count()
    case ('wagon')
      n = berth_count
    case ('truck')
      n = truck_berth_count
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
        if (flag_of(code) == flag_scrap) cycle        ! une bobine au rebut ne se prépare pas et ne part pas
        oldest = number_of(code)
        kind = k
        index = i
      end do
    end do
  end subroutine oldest_coil

  ! La plus ancienne bobine de la halle (stock ou poste) qu'on peut prendre et que la place
  ! d'arrivée accepte : ce sont les règles de pose qui trient, pas cette recherche.
  ! "index" vaut 0 s'il n'y en a pas.
  subroutine oldest_for(st, to_kind, to, kind, index)
    type(stock_t), intent(in) :: st
    character(*), intent(in)  :: to_kind
    integer, intent(in)  :: to
    integer, intent(out) :: kind, index
    integer :: k, i, code, oldest

    kind = 0
    index = 0
    oldest = huge(1)
    do k = 1, size(hall_kinds)
      do i = 1, count_of(trim(hall_kinds(k)))
        code = st%coil_at(trim(hall_kinds(k)), i)
        if (code == 0 .or. number_of(code) >= oldest) cycle
        if (len(st%take_refusal(trim(hall_kinds(k)), i)) > 0) cycle
        if (len(st%put_refusal(to_kind, to, code)) > 0) cycle
        oldest = number_of(code)
        kind = k
        index = i
      end do
    end do
  end subroutine oldest_for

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

  ! La bobine du poste i n'a plus rien à y faire : elle est au rebut, ou elle a été
  ! remise à l'état brut par un humain ("à reconditionner") et aucun traitement n'y court.
  pure function stray(st, i) result(yes)
    type(stock_t), intent(in) :: st
    integer, intent(in) :: i
    logical :: yes

    yes = .false.
    if (st%post(i) == 0 .or. posts(i)%kind == 'check' .or. posts(i)%kind == 'scrap') return
    yes = flag_of(st%post(i)) == flag_scrap .or. &
          (status_of(st%post(i)) == status_raw .and. st%post_ready(i) <= 0.0_dp)
  end function stray

  ! Une bobine au rebut qu'on peut prendre et qui n'est pas encore dans la zone des rebuts.
  ! Les postes d'abord, pour les libérer, puis le stock. "index" vaut 0 s'il n'y en a pas.
  subroutine scrap_to_move(st, kind, index)
    type(stock_t), intent(in) :: st
    integer, intent(out) :: kind, index
    integer :: k, order(3)

    order = [3, 1, 2]                            ! post, cradle, saddle : les bobines tombées ont leur bouton
    do k = 1, size(order)
      kind = order(k)
      do index = 1, count_of(trim(hall_kinds(kind)))
        if (flag_of(st%coil_at(trim(hall_kinds(kind)), index)) /= flag_scrap) cycle
        if (len(st%take_refusal(trim(hall_kinds(kind)), index)) > 0) cycle
        if (kind == 3) then
          if (posts(index)%kind == 'scrap') cycle
        end if
        return
      end do
    end do
    kind = 0
    index = 0
  end subroutine scrap_to_move

  ! Parmi les postes occupés d'une sorte, celui dont le traitement finit le plus tôt.
  ! 0 s'il n'y en a pas, ou s'ils sont dans une zone fermée.
  pure function earliest_post(st, kind) result(index)
    type(stock_t), intent(in) :: st
    character(*), intent(in)  :: kind
    integer  :: index, i
    real(dp) :: best

    index = 0
    best = huge(1.0_dp)
    do i = 1, post_count
      if (posts(i)%kind /= kind .or. len(st%take_refusal('post', i)) > 0) cycle
      if (stray(st, i)) cycle
      if (st%post_ready(i) < best) then
        best = st%post_ready(i)
        index = i
      end if
    end do
  end function earliest_post

  ! Décharge chaque berce pleine du train vers la meilleure place de stock.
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
    do w = 1, berth_count
      if (.not. st%train .or. st%wagon(w) == 0) cycle
      call best_storage(st, st%wagon(w), wagon_x(w), wagon_y(), speed, kind, best)
      if (best == 0) cycle                      ! aucune place pour cette bobine : on essaie la suivante
      call move(h, st, speed, crane, 'wagon', w, trim(hall_kinds(kind)), best, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_unload

  ! Charge chaque berce vide du train avec la plus ancienne des bobines que le train accepte :
  ! emballée, pas au rebut, et dont le destinataire se livre par train.
  ! Une bobine qui en porte une autre n'est pas prenable.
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
    do w = 1, berth_count
      if (.not. st%train .or. st%wagon(w) /= 0) cycle
      call oldest_for(st, 'wagon', w, kind, best)
      if (best == 0) exit                       ! plus aucune bobine à prendre pour le train
      call move(h, st, speed, crane, trim(hall_kinds(kind)), best, 'wagon', w, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_load

  ! Juge une prise ou une pose faite à la main, sans calculer de trajet : le pont est déjà sur place.
  ! Sans place d'arrivée ("to_kind" vide), dit seulement si on peut prendre la bobine.
  ! Avec une place d'arrivée, prend la bobine et la pose, à l'heure de l'horloge, et rend le
  ! mouvement comme le fait "move", avec une durée nulle.
  subroutine plan_check(st, from_kind, from, to_kind, to)
    type(stock_t), intent(inout) :: st
    character(*), intent(in) :: from_kind, to_kind
    integer, intent(in) :: from, to
    character(:), allocatable :: reason
    integer  :: coil, before
    real(dp) :: x, y, ready

    reason = st%take_refusal(from_kind, from)
    ! À la main, on ne reprend pas une bobine dont le traitement n'est pas fini.
    if (len(reason) == 0 .and. from_kind == 'post') then
      if (st%post_ready(from) > st%clock) reason = 'Le traitement de cette bobine n''est pas fini.'
    end if
    if (len(reason) == 0 .and. len(to_kind) > 0) then
      if (.not. is_place(to_kind, to)) reason = 'Cette place n''existe pas.'
    end if
    if (len(reason) == 0 .and. len(to_kind) > 0) then
      ! La bobine quitte d'abord sa place : elle ne peut pas servir d'appui à sa propre pose.
      call st%take(from_kind, from, coil)
      reason = st%put_refusal(to_kind, to, coil)
    end if
    if (len(reason) > 0) then
      print '(a)', '{"ok":false,"reason":"'//reason//'"}'
      return
    end if
    if (len(to_kind) == 0) then
      print '(a)', '{"ok":true}'
      return
    end if
    before = status_of(coil)
    call st%put(to_kind, to, coil)
    ready = 0.0_dp
    if (to_kind == 'post') ready = st%post_ready(to)
    call place_xy(to_kind, to, x, y)
    print '(a)', '{"ok":true,"moves":['
    print '(a, 5(i0, a))', '{"coil":', number_of(coil), ',"fromKind":"'//from_kind//'","from":', from, &
      ',"toKind":"'//to_kind//'","to":', to, ',"before":', before, ',"status":', status_of(st%coil_at(to_kind, to)), ','
    print '(a)', '"start":'//num(st%clock)//',"wait":0,"ready":'//num(ready)//',"pickTime":0,"time":0,'
    print '(a)', '"points":[['//num(x)//','//num(y)//','//num(rest_top(to_kind, to, coil))//']]}'
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_check

  ! Une bobine de taille "coil_size" tombe du pont en (x, y). Dit sur quoi elle tombe :
  !   "base"    la hauteur de ce qu'il y a dessous, 0 si c'est le sol nu ;
  !   "touched" les bobines qu'elle heurte, celles du dessus de la pile.
  ! Rien n'est changé dans l'état : c'est le serveur qui inscrit la bobine tombée.
  subroutine plan_fall(st, coil_size, x, y)
    type(stock_t), intent(in) :: st
    integer, intent(in)  :: coil_size
    real(dp), intent(in) :: x, y
    character(6), parameter :: kinds(6) = ['wagon ', 'truck ', 'cradle', 'saddle', 'post  ', 'floor ']
    real(dp) :: d, base, px, py, top
    integer  :: k, i, code, w, t
    logical  :: first

    if (coil_size < 1 .or. coil_size > 3 .or. x < 0.0_dp .or. x > hall_length .or. y < 0.0_dp .or. y > hall_width) then
      print '(a)', '{"ok":false,"reason":"Chute impossible a cet endroit."}'
      return
    end if
    d = coil_diameters(coil_size)
    ! Le plancher d'un wagon ou le plateau d'un camion, s'il y en a un dessous.
    base = 0.0_dp
    if (st%train) then
      do w = 1, wagon_count
        if (abs(x - wagon_body_x(w)) < (wagon_length + d)/2 .and. abs(y - wagon_y()) < (wagon_width + coil_width)/2) &
          base = max(base, wagon_height)
      end do
    end if
    do t = 1, truck_count
      if (st%truck_here(t) == 0) cycle
      if (abs(x - truck_body_x(t)) < (truck_length + d)/2 .and. abs(y - truck_body_y(t)) < (truck_width + coil_width)/2) &
        base = max(base, truck_height)
    end do
    ! Puis les bobines : la plus haute de celles qu'elle recouvre.
    do k = 1, size(kinds)
      do i = 1, count_of(trim(kinds(k)))
        code = st%coil_at(trim(kinds(k)), i)
        if (code == 0) cycle
        call place_xy(trim(kinds(k)), i, px, py)
        if (overlap(x, y, d, px, py, diameter_of(code))) base = max(base, rest_top(trim(kinds(k)), i, code))
      end do
    end do
    print '(a)', '{"ok":true,"base":'//num(base)//',"touched":['
    ! Elle heurte les bobines du dessus : celles dont le sommet est à moins d'un demi-mètre sous elle.
    first = .true.
    do k = 1, size(kinds)
      do i = 1, count_of(trim(kinds(k)))
        code = st%coil_at(trim(kinds(k)), i)
        if (code == 0) cycle
        call place_xy(trim(kinds(k)), i, px, py)
        top = rest_top(trim(kinds(k)), i, code)
        if (.not. overlap(x, y, d, px, py, diameter_of(code)) .or. top < base - 0.5_dp) cycle
        print '(a, i0, a, i0, a)', merge(' ', ',', first)//'{"kind":"'//trim(kinds(k))//'","index":', i, &
          ',"coil":', number_of(code), '}'
        first = .false.
      end do
    end do
    print '(a)', ']}'
  end subroutine plan_fall

  ! Charge le camion de la place "spot" : chaque berce vide reçoit la plus ancienne des bobines
  ! que ce camion accepte. Un camion ordinaire prend les bobines emballées de son destinataire ;
  ! celui de l'aciérie prend les rebuts.
  subroutine plan_truck(h, st, speed, spot)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer, intent(in)  :: spot
    integer :: b, kind, best, crane(3), moves
    logical :: ok

    if (spot < 1 .or. spot > truck_count) then
      print '(a)', '{"ok":false,"reason":"Cette place de camion n''existe pas."}'
      return
    end if
    if (st%truck_here(spot) == 0) then
      print '(a)', '{"ok":false,"reason":"Aucun camion sur cette place."}'
      return
    end if
    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    print '(a)', '{"ok":true,"moves":['
    do b = (spot - 1)*truck_cradles + 1, spot*truck_cradles
      if (st%truck(b) /= 0) cycle
      call oldest_for(st, 'truck', b, kind, best)
      if (best == 0) exit                       ! plus aucune bobine pour ce camion
      call move(h, st, speed, crane, trim(hall_kinds(kind)), best, 'truck', b, moves, ok)
      if (.not. ok) exit
    end do
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_truck

  ! Prépare des bobines pour le départ. D'abord, le pont fait le ménage : les bobines au rebut vont
  ! dans la zone des rebuts, d'où qu'elles viennent, tant qu'il y reste un poste libre. Puis il
  ! dégage les postes de traitement : une bobine au rebut qui n'a pas trouvé de place, ou une bobine
  ! remise à l'état brut par un humain, retourne en stock. Ensuite, en trois temps :
  !   1. les plus anciennes bobines brutes du stock vont au cerclage, tant qu'il reste un poste libre ;
  !   2. les bobines cerclées des postes vont à l'emballage ;
  !   3. les bobines emballées des postes retournent en stock.
  subroutine plan_prepare(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer :: i, kind, from, to, crane(3), moves
    logical :: ok

    ! Une bobine au sol : on ne prépare rien tant qu'elle n'est pas débarrassée.
    if (any(st%floor /= 0)) then
      print '(a)', '{"ok":false,"reason":"Une bobine est tombee : debarrasse-la d''abord, avec le bouton \"Debarrasser\"."}'
      return
    end if
    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    ok = .true.
    print '(a)', '{"ok":true,"moves":['
    do while (ok)
      to = free_post(st, 'scrap')
      call scrap_to_move(st, kind, from)
      if (to == 0 .or. from == 0) exit
      call move(h, st, speed, crane, trim(hall_kinds(kind)), from, 'post', to, moves, ok)
    end do
    do i = 1, post_count
      if (.not. ok) exit
      if (.not. stray(st, i) .or. len(st%take_refusal('post', i)) > 0) cycle
      call best_storage(st, st%post(i), posts(i)%x, posts(i)%y, speed, kind, to)
      if (to == 0) cycle
      call move(h, st, speed, crane, 'post', i, trim(hall_kinds(kind)), to, moves, ok)
    end do
    do while (ok)
      to = free_post(st, 'strapping')
      call oldest_coil(st, status_raw, storage_kinds, kind, from)
      if (to == 0 .or. from == 0) exit
      call move(h, st, speed, crane, trim(hall_kinds(kind)), from, 'post', to, moves, ok)
    end do
    ! Du cerclage vers l'emballage, puis de l'emballage vers le stock : à chaque fois,
    ! on prend d'abord la bobine dont le traitement finit le plus tôt, pour attendre le moins possible.
    do while (ok)
      i = earliest_post(st, 'strapping')
      to = free_post(st, 'packing')
      if (i == 0 .or. to == 0) exit
      call move(h, st, speed, crane, 'post', i, 'post', to, moves, ok)
    end do
    do while (ok)
      i = earliest_post(st, 'packing')
      if (i == 0) exit
      call best_storage(st, st%post(i), posts(i)%x, posts(i)%y, speed, kind, to)
      if (to == 0) exit                         ! le stock est plein : les bobines restent sur leur poste
      call move(h, st, speed, crane, 'post', i, trim(hall_kinds(kind)), to, moves, ok)
    end do
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_prepare

  ! Débarrasse les bobines tombées du pont : chacune part en zone des rebuts, et rien d'autre ne bouge.
  subroutine plan_clear(h, st, speed)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in) :: speed(3)
    integer :: i, to, crane(3), moves
    logical :: ok

    if (.not. any(st%floor /= 0)) then
      print '(a)', '{"ok":false,"reason":"Aucune bobine tombee a debarrasser."}'
      return
    end if
    if (free_post(st, 'scrap') == 0) then
      print '(a)', '{"ok":false,"reason":"La zone des rebuts est pleine."}'
      return
    end if
    call st%fill(h)
    crane = hook_on(h, st%crane(1), st%crane(2))
    moves = 0
    ok = .true.
    print '(a)', '{"ok":true,"moves":['
    do i = 1, size(st%floor)
      if (.not. ok) exit
      if (st%floor(i) == 0) cycle
      if (len(st%take_refusal('floor', i)) > 0) cycle
      to = free_post(st, 'scrap')
      if (to == 0) exit
      call move(h, st, speed, crane, 'floor', i, 'post', to, moves, ok)
    end do
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_clear

  ! Un mouvement choisi à la main : telle bobine, de telle place vers telle place.
  ! "duration" est une durée de traitement imposée pour cette bobine ; 0 pour la durée calculée.
  subroutine plan_move(h, st, speed, from_kind, from, to_kind, to, duration)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in)     :: speed(3)
    character(*), intent(in) :: from_kind, to_kind
    integer, intent(in)      :: from, to
    real(dp), intent(in)     :: duration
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
    call move(h, st, speed, crane, from_kind, from, to_kind, to, moves, ok, duration)
    print '(a)', '],"clock":'//num(st%clock)//'}'
  end subroutine plan_move

  ! Range le pont : un trajet à vide de sa position jusqu'au garage, crochet tout en haut.
  subroutine plan_park(h, st, speed)
    type(hall_t), intent(inout) :: h
    type(stock_t), intent(in)   :: st
    real(dp), intent(in) :: speed(3)

    call plan_single(h, st, speed, st%crane, crane_parking, top=.true.)
  end subroutine plan_park

  ! Un seul trajet à vide entre deux points au sol : le clic dans la page.
  ! Avec top=.true., le crochet finit tout en haut au lieu de descendre.
  subroutine plan_single(h, st, speed, from, to, top)
    type(hall_t), intent(inout) :: h
    type(stock_t), intent(in)   :: st
    real(dp), intent(in) :: speed(3), from(2), to(2)
    logical, intent(in), optional :: top
    integer, allocatable :: path(:, :)
    integer  :: start(3), goal(3), explored
    real(dp) :: travel_time
    logical  :: found

    call st%fill(h)
    h%margin = empty_margin
    start = hook_on(h, from(1), from(2))
    goal = hook_on(h, to(1), to(2))
    if (present(top)) then
      if (top) goal(3) = h%nz
    end if
    call find_path(h, start, goal, speed, turns_empty(), path, travel_time, explored, found)
    if (.not. found) then
      print '(a)', '{"ok":false,"reason":"Aucun trajet entre ces deux points."}'
      return
    end if
    print '(a)', '{"ok":true,"moves":[{"coil":0,"fromKind":"","from":0,"toKind":"","to":0,'
    print '(a)', '"start":'//num(st%clock)//',"wait":0,"pickTime":0,"time":'//num(travel_time)//',"points":['
    call print_points(h, path, speed, turns_empty(), 0.0_dp, .true.)
    print '(a)', ']}],"clock":'//num(st%clock + travel_time)//'}'
  end subroutine plan_single

  ! Un mouvement complet. Met à jour le stock, la carte des hauteurs, la position du pont et l'horloge.
  !
  ! L'horloge avance de trois durées : le trajet à vide, l'attente, le trajet en charge.
  ! L'attente n'existe qu'à la prise sur un poste : si le traitement n'est pas fini quand le
  ! pont arrive, il reste au-dessus du poste jusqu'à la fin.
  ! "duration", facultatif, impose la durée du traitement si la bobine est posée sur un poste.
  subroutine move(h, st, speed, crane, from_kind, from, to_kind, to, moves, ok, duration)
    type(hall_t), intent(inout)  :: h
    type(stock_t), intent(inout) :: st
    real(dp), intent(in)    :: speed(3)
    integer, intent(inout)  :: crane(3), moves
    character(*), intent(in) :: from_kind, to_kind
    integer, intent(in)     :: from, to
    logical, intent(out)    :: ok
    real(dp), intent(in), optional :: duration
    integer, allocatable :: empty(:, :), loaded(:, :)
    integer  :: pick(3), drop(3), coil, explored, before
    real(dp) :: empty_time, loaded_time, x1, y1, x2, y2, start, wait, ready

    call place_xy(from_kind, from, x1, y1)
    call place_xy(to_kind, to, x2, y2)
    coil = st%coil_at(from_kind, from)
    start = st%clock

    ! À vide jusqu'au sommet de la bobine à prendre.
    h%margin = empty_margin
    pick = h%cell(x1, y1, 0.0_dp)
    pick(3) = layer(h, rest_top(from_kind, from, coil))
    call find_path(h, crane, pick, speed, turns_empty(), empty, empty_time, explored, ok)
    if (.not. ok) return

    ! Sur un poste, on attend la fin du traitement.
    wait = 0.0_dp
    if (from_kind == 'post') wait = max(0.0_dp, st%post_ready(from) - (start + empty_time))

    ! La bobine quitte sa place.
    call st%take(from_kind, from, coil)
    call st%fill(h)
    before = status_of(coil)

    ! En charge jusqu'à la place de dépose. Le crochet tient le sommet de la bobine :
    ! il s'arrête à l'altitude qu'aura ce sommet une fois la bobine posée.
    ! La garde grandit du diamètre de la bobine, qui pend sous le crochet.
    h%margin = empty_margin + diameter_of(coil)
    drop = h%cell(x2, y2, 0.0_dp)
    drop(3) = layer(h, rest_top(to_kind, to, coil))
    call find_path(h, pick, drop, speed, turns_loaded(coil), loaded, loaded_time, explored, ok)
    h%margin = empty_margin
    if (.not. ok) return

    ! La bobine est posée à l'heure d'arrivée : c'est là que commence un éventuel traitement.
    st%clock = start + empty_time + wait + loaded_time
    call st%put(to_kind, to, coil, duration)
    call st%fill(h)
    crane = drop
    ready = 0.0_dp
    if (to_kind == 'post') ready = st%post_ready(to)

    if (moves > 0) print '(a)', ','
    moves = moves + 1
    ! "before" et "status" : l'état de la bobine avant et après ce mouvement (0 brute, 1 cerclée, 2 emballée).
    ! "start"  : l'heure de départ du pont. "wait" : l'attente au-dessus du poste de prise.
    ! "ready"  : l'heure de fin du traitement lancé par la pose, 0 s'il n'y en a pas.
    ! "pickTime" et "time" sont comptés depuis "start".
    print '(a, 5(i0, a))', '{"coil":', number_of(coil), ',"fromKind":"'//from_kind//'","from":', from, &
      ',"toKind":"'//to_kind//'","to":', to, ',"before":', before, ',"status":', status_of(st%coil_at(to_kind, to)), ','
    print '(a)', '"start":'//num(start)//',"wait":'//num(wait)//',"ready":'//num(ready)//','
    print '(a)', '"pickTime":'//num(empty_time + wait)//',"time":'//num(empty_time + wait + loaded_time)//',"points":['
    call print_points(h, empty, speed, turns_empty(), 0.0_dp, .false.)
    call print_points(h, loaded, speed, turns_loaded(coil), empty_time + wait, .true.)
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
  !   doors   : les portes, avec leur rôle (track, truck, people)
  subroutine print_layout(h, speed)
    type(hall_t), intent(in) :: h
    real(dp), intent(in) :: speed(3)
    integer :: n

    print '(a)', '{"length":'//num(h%nx*h%step)//',"width":'//num(h%ny*h%step)//',"top":'//num(h%altitude(h%nz))//','
    print '(a)', '"speed":['//num(speed(1))//','//num(speed(2))//','//num(speed(3))//'],'
    print '(a)', '"coilWidth":'//num(coil_width)//','
    print '(a)', '"coilDiameters":['//num(coil_diameters(1))//','//num(coil_diameters(2))//','//num(coil_diameters(3))//'],'
    print '(a)', '"wagonHeight":'//num(wagon_height)//',"wagonLength":'//num(wagon_length)//',"wagonWidth":'//num(wagon_width)//','
    print '(a, i0, a, i0, a)', '"wagonCradles":', wagon_cradles, ',"truckCradles":', truck_cradles, ','
    print '(a)', '"truckHeight":'//num(truck_height)//',"truckLength":'//num(truck_length)//',"truckWidth":'//num(truck_width)//','
    print '(a)', '"rowPitch":'//num(row_pitch)//',"parking":['//num(crane_parking(1))//','//num(crane_parking(2))//'],' &
      //'"home":['//num(crane_home(1))//','//num(crane_home(2))//'],'
    print '(a)', '"zones":['
    do n = 1, zone_count
      print '(a, 3(i0, a))', '{"name":"'//trim(clean(zones(n)%name))//'","size":', zones(n)%size, ',"start":'//num(zones(n)%x) &
        //',"end":'//num(zones(n)%x + zones(n)%columns*zone_pitch(n))//',"pitch":'//num(zone_pitch(n)) &
        //',"y":'//num(zones(n)%y)//',"rows":', zones(n)%rows, ',"columns":', zones(n)%columns, &
        '}'//merge(',', ' ', n < zone_count)
    end do
    print '(a)', '],"areas":['
    do n = 1, size(areas)
      print '(a)', '{"kind":"'//trim(areas(n)%kind)//'","name":"'//trim(clean(areas(n)%name))//'","x1":'//num(areas(n)%x1) &
        //',"y1":'//num(areas(n)%y1)//',"x2":'//num(areas(n)%x2)//',"y2":'//num(areas(n)%y2)//'}' &
        //merge(',', ' ', n < size(areas))
    end do
    print '(a)', '],"posts":['
    do n = 1, post_count
      print '(a)', '['//num(posts(n)%x)//','//num(posts(n)%y)//',"'//trim(posts(n)%kind)//'"]'//merge(',', ' ', n < post_count)
    end do
    print '(a)', '],"doors":['
    do n = 1, size(doors)
      print '(a)', '{"kind":"'//trim(doors(n)%kind)//'","name":"'//trim(clean(doors(n)%name))//'","x":' &
        //num(doors(n)%x)//',"y":'//num(doors(n)%y) &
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
    ! "wagons" : les berces du train, qui sont les places : x, y, numéro du wagon.
    ! "wagonBodies" : le centre de chaque wagon, pour le dessiner.
    print '(a)', '],"wagons":['
    do n = 1, berth_count
      print '(a, i0, a)', '['//num(wagon_x(n))//','//num(wagon_y())//',', wagon_of(n), ']'//merge(',', ' ', n < berth_count)
    end do
    print '(a)', '],"wagonBodies":['
    do n = 1, wagon_count
      print '(a)', '['//num(wagon_body_x(n))//','//num(wagon_y())//']'//merge(',', ' ', n < wagon_count)
    end do
    ! "trucks" : par place de camion, son nom et le centre du plateau. "truckBerths" : les berces, x, y, numéro de la place.
    print '(a)', '],"trucks":['
    do n = 1, truck_count
      print '(a)', '{"name":"'//trim(clean(areas(truck_area(n))%name))//'","x":'//num(truck_body_x(n))//',"y":' &
        //num(truck_body_y(n))//'}'//merge(',', ' ', n < truck_count)
    end do
    print '(a)', '],"truckBerths":['
    do n = 1, truck_berth_count
      print '(a, i0, a)', '['//num(truck_x(n))//','//num(truck_y(n))//',', truck_of(n), ']'//merge(',', ' ', n < truck_berth_count)
    end do
    print '(a)', ']}'
  end subroutine print_layout

end module planner
