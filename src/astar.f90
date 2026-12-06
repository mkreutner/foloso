! Recherche du trajet le plus rapide d'un pont entre deux cases de la halle.
!
! Les trois axes (pont, chariot, levage) bougent en même temps. Le coût d'un pas
! est donc le temps de l'axe le plus lent, pas une distance :
!     temps = max(|dx|/vx, |dy|/vy, |dz|/vz)
!
! Un changement de direction coûte du temps en plus, comme un freinage suivi
! d'une relance. Le trajet trouvé est donc rapide ET droit : il ne zigzague pas.
! Pour compter les changements de direction, la recherche doit savoir d'où le
! pont arrive. Un état n'est plus une case, mais une case ET la direction du
! dernier pas (27 possibilités : 26 directions, plus "à l'arrêt" au départ).
!
! La recherche se fait en deux passes :
!   1. "flood" part du but et calcule, pour chaque case, le temps le plus court
!      jusqu'au but en contournant les obstacles, sans compter les changements
!      de direction. C'est une recherche simple, sur les cases seules.
!   2. La recherche complète part du départ, avec les directions. Elle se sert
!      de la passe 1 comme estimation du temps restant, plus un changement de
!      direction quand la direction actuelle ne mène pas au but.
! Cette estimation ne surestime jamais : le trajet trouvé est le moins coûteux.
! À estimation égale, on sort d'abord l'état le plus avancé : la recherche file
! vers le but au lieu d'explorer tous les trajets ex æquo.
module astar
  use kinds, only: dp
  use hall, only: hall_t
  use heap, only: heap_t
  implicit none
  private
  public :: find_path, time_between, turn_time

  ! Une direction est un pas (di, dj, dk), chaque terme valant -1, 0 ou 1.
  ! Son numéro va de 1 à 27 ; le numéro 14 est le pas nul (0, 0, 0) : à l'arrêt.
  integer, parameter :: directions = 27, stopped = 14
  ! Poids du départage entre états de même estimation. Très petit : il ne change
  ! jamais l'ordre entre deux estimations différentes (elles diffèrent d'au moins 1/6 s).
  real(dp), parameter :: tie = 1.0e-6_dp

  ! Les tableaux de la recherche, un élément par état : 27 fois le nombre de cases.
  ! Ils sont gardés d'une recherche à l'autre, car les remettre à zéro à chaque
  ! fois coûterait plus cher que la recherche elle-même. À la place, "seen" dit
  ! pour chaque état quelle recherche l'a touché en dernier : un état que la
  ! recherche en cours n'a pas encore touché est considéré comme neuf.
  real(dp), allocatable, save :: cost(:)     ! temps du meilleur chemin connu jusqu'à l'état
  integer, allocatable, save  :: parent(:)   ! état précédent sur ce chemin, 0 au départ
  integer, allocatable, save  :: seen(:)     ! numéro de la dernière recherche qui a touché l'état
  real(dp), allocatable, save :: to_goal(:)  ! par case : temps jusqu'au but, obstacles contournés
  integer, save :: search = 0                ! numéro de la recherche en cours

contains

  ! turn_cost : secondes perdues à un changement de direction,
  !             (1) horizontal (pont ou chariot), (2) vertical (levage).
  subroutine find_path(h, start, goal, speed, turn_cost, path, travel_time, explored, found)
    type(hall_t), intent(in) :: h
    integer, intent(in)      :: start(3), goal(3)
    real(dp), intent(in)     :: speed(3)            ! vitesses des axes X, Y, Z en m/s
    real(dp), intent(in)     :: turn_cost(2)
    integer, allocatable, intent(out) :: path(:, :) ! (3, nombre de cases), du départ au but
    real(dp), intent(out)    :: travel_time         ! secondes, pénalités comprises
    integer, intent(out)     :: explored            ! états sortis du tas
    logical, intent(out)     :: found

    type(heap_t) :: open_list
    real(dp), parameter :: unreachable = huge(1.0_dp)
    real(dp) :: f, candidate, known, limit
    integer  :: cells, current, next, last, c(3), m(3), arrival(3), length

    ! Un état porte le numéro : case + cells*(direction - 1).
    cells = h%nx*h%ny*h%nz
    if (allocated(seen)) then
      if (size(seen) /= cells*directions) deallocate (cost, parent, seen, to_goal)
    end if
    if (.not. allocated(seen)) then
      allocate (cost(cells*directions), parent(cells*directions), to_goal(cells))
      allocate (seen(cells*directions), source=0)
      search = 0
    end if
    search = search + 1

    found = .false.
    explored = 0
    travel_time = 0.0_dp
    last = 0
    allocate (path(3, 0))
    if (.not. passable(start)) return
    if (.not. passable(goal)) return

    call flood()
    if (to_goal(index_of(h, start)) >= unreachable) return   ! le but est enfermé

    current = index_of(h, start) + cells*(stopped - 1)
    cost(current) = 0.0_dp
    parent(current) = 0
    seen(current) = search
    call open_list%push(remaining(start, [0, 0, 0]), current)

    do while (.not. open_list%is_empty())
      call open_list%pop(f, current)
      c = cell_of(h, mod(current - 1, cells) + 1)
      arrival = step_of((current - 1)/cells + 1)
      ! Entrée périmée : cet état a été atteint depuis par un chemin moins coûteux.
      if (f > (1.0_dp - tie)*cost(current) + remaining(c, arrival) + 1.0e-9_dp) cycle
      explored = explored + 1
      if (all(c == goal)) then
        found = .true.
        last = current
        exit
      end if
      call visit_neighbours()
    end do

    if (.not. found) return
    travel_time = cost(last)

    ! Le trajet se lit à l'envers, du but vers le départ, en suivant les parents.
    length = 0
    current = last
    do while (current /= 0)
      length = length + 1
      current = parent(current)
    end do
    deallocate (path)
    allocate (path(3, length))
    current = last
    do while (current /= 0)
      path(:, length) = cell_of(h, mod(current - 1, cells) + 1)
      length = length - 1
      current = parent(current)
    end do

  contains

    ! Passe 1 : temps de chaque case jusqu'au but, sans les changements de direction.
    ! Elle part du but et s'étend de proche en proche (algorithme de Dijkstra).
    ! Elle s'arrête quand le départ est atteint : les cases plus lointaines que lui
    ! reçoivent son temps, qui est un minimum sûr pour elles.
    subroutine flood()
      type(heap_t) :: border
      integer  :: d, id, other, p(3), q(3)
      real(dp) :: t, reach

      to_goal = unreachable
      id = index_of(h, goal)
      to_goal(id) = 0.0_dp
      limit = unreachable
      call border%push(0.0_dp, id)
      do while (.not. border%is_empty())
        call border%pop(t, id)
        if (t > to_goal(id)) cycle                 ! entrée périmée
        p = cell_of(h, id)
        if (all(p == start)) then
          limit = t
          exit
        end if
        do d = 1, directions
          if (d == stopped) cycle
          q = p + step_of(d)
          if (.not. passable(q)) cycle
          other = index_of(h, q)
          reach = t + time_between(h, p, q, speed)
          if (reach < to_goal(other)) then
            to_goal(other) = reach
            call border%push(reach, other)
          end if
        end do
      end do
      ! Les cases encore dans le tas, ou jamais atteintes, sont au moins aussi loin que le départ.
      if (limit < unreachable) to_goal = min(to_goal, limit)
    end subroutine flood

    ! Les 26 voisins de la case courante.
    subroutine visit_neighbours()
      integer :: d, move(3)

      do d = 1, directions
        if (d == stopped) cycle
        move = step_of(d)
        m = c + move
        if (.not. passable(m)) cycle
        next = index_of(h, m) + cells*(d - 1)
        candidate = cost(current) + time_between(h, c, m, speed) + turn_time(arrival, move, turn_cost)
        known = huge(1.0_dp)
        if (seen(next) == search) known = cost(next)
        if (candidate < known) then
          seen(next) = search
          cost(next) = candidate
          parent(next) = current
          call open_list%push((1.0_dp - tie)*candidate + remaining(m, move), next)
        end if
      end do
    end subroutine visit_neighbours

    ! Estimation du temps restant depuis la case p, où l'on arrive par le pas "move".
    ! C'est le temps de la passe 1, plus un changement de direction s'il est
    ! inévitable : en continuant tout droit, on ne passerait pas par le but.
    pure function remaining(p, move) result(t)
      integer, intent(in) :: p(3), move(3)
      real(dp) :: t
      integer  :: delta(3), steps

      delta = goal - p
      t = to_goal(index_of(h, p))
      if (all(delta == 0)) return                  ! au but : il ne reste rien
      if (all(move == 0)) return                   ! à l'arrêt : le premier pas est gratuit
      ! Horizontal : il faut que le reste du chemin soit un multiple du pas actuel.
      steps = maxval(abs(delta(1:2)))
      if (any(delta(1:2) /= steps*move(1:2)) .or. (steps == 0 .and. any(move(1:2) /= 0))) t = t + turn_cost(1)
      ! Vertical : immobile alors qu'il reste à monter ou descendre, ou dans le mauvais sens.
      if (delta(3) /= 0 .or. move(3) /= 0) then
        if (move(3) == 0 .or. delta(3)*move(3) <= 0) t = t + turn_cost(2)
      end if
    end function remaining

    ! Une case est praticable si elle est libre. Au-dessus du départ et de l'arrivée,
    ! le crochet descend jusqu'à l'obstacle lui-même : c'est là qu'il prend ou pose.
    pure function passable(p) result(ok)
      integer, intent(in) :: p(3)
      logical :: ok

      ok = h%is_free(p(1), p(2), p(3))
      if (ok) return
      if (p(1) < 1 .or. p(1) > h%nx .or. p(2) < 1 .or. p(2) > h%ny .or. p(3) < 1 .or. p(3) > h%nz) return
      if (h%blocked(p(1), p(2))) return          ! zone fermée : aucune exception
      if (all(p(1:2) == start(1:2)) .or. all(p(1:2) == goal(1:2))) then
        ok = h%altitude(p(3)) >= h%height(p(1), p(2)) - 1.0e-9_dp
      end if
    end function passable

  end subroutine find_path

  ! Temps pour aller d'une case à une autre en ligne droite, axes simultanés.
  pure function time_between(h, a, b, speed) result(t)
    type(hall_t), intent(in) :: h
    integer, intent(in)      :: a(3), b(3)
    real(dp), intent(in)     :: speed(3)
    real(dp) :: t
    t = h%step*maxval(abs(b - a)/speed)
  end function time_between

  ! Secondes perdues en passant du pas "before" au pas "after".
  ! Le premier pas, depuis l'arrêt, ne coûte rien.
  pure function turn_time(before, after, turn_cost) result(t)
    integer, intent(in)  :: before(3), after(3)
    real(dp), intent(in) :: turn_cost(2)
    real(dp) :: t

    t = 0.0_dp
    if (all(before == 0)) return
    if (any(before(1:2) /= after(1:2))) t = t + turn_cost(1)
    if (before(3) /= after(3)) t = t + turn_cost(2)
  end function turn_time

  ! Le pas (di, dj, dk) qui porte le numéro d, de 1 à 27.
  pure function step_of(d) result(move)
    integer, intent(in) :: d
    integer :: move(3)
    move(1) = mod(d - 1, 3) - 1
    move(2) = mod((d - 1)/3, 3) - 1
    move(3) = (d - 1)/9 - 1
  end function step_of

  ! Numéro d'une case dans les tableaux à une dimension.
  pure function index_of(h, c) result(id)
    type(hall_t), intent(in) :: h
    integer, intent(in)      :: c(3)
    integer :: id
    id = c(1) + h%nx*((c(2) - 1) + h%ny*(c(3) - 1))
  end function index_of

  pure function cell_of(h, id) result(c)
    type(hall_t), intent(in) :: h
    integer, intent(in)      :: id
    integer :: c(3), rest
    rest = id - 1
    c(1) = mod(rest, h%nx) + 1
    rest = rest/h%nx
    c(2) = mod(rest, h%ny) + 1
    c(3) = rest/h%ny + 1
  end function cell_of

end module astar
