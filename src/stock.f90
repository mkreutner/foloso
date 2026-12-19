! Le contenu de la halle : les zones de rangement, le train et ses wagons.
!
! Les bobines sont couchées sur l'arrondi. Il y a cinq sortes de places :
!   wagon   une berce d'un wagon du train : un wagon en porte plusieurs, alignées le long de la voie ;
!   truck   une berce d'un camion, quand il y en a un sur sa place ;
!   cradle  un berceau, au SOL ;
!   saddle  un creux, au SOL+1 : la bobine repose sur les deux bobines voisines du dessous ;
!   floor   une bobine tombée du pont : elle reste là où elle est tombée, hors de toute place prévue.
!           On peut la reprendre, jamais en poser une par terre ;
!   post    un poste de cerclage ou d'emballage, au sol.
!
! Les zones sont décrites dans le fichier de la halle (voir site.f90). Les berceaux sont numérotés zone par zone,
! rangée par rangée, de gauche à droite.
! Les creux aussi : le creux numéro c d'une rangée est entre les berceaux c et c+1.
!
! L'état arrive par un fichier texte écrit par le serveur :
!   ligne 1  : 1 si un train est sur la voie, 0 sinon
!   ligne 2  : la bobine de chaque berce du train, wagon après wagon (0 = vide)
!   ligne 3  : la position du pont, x et y en mètres
!   ensuite  : la bobine de chaque berceau, une rangée par ligne
!   ensuite  : la bobine de chaque creux
!   ensuite  : la bobine de chaque poste
!   ensuite  : le nombre de zones fermées, puis pour chacune x1 y1 x2 y2 en mètres
!   ensuite  : l'horloge de la simulation, en secondes
!   ensuite  : pour chaque poste, l'heure de fin du traitement en cours (0 = aucun)
!   ensuite  : pour chaque place de camion, le rang du partenaire du camion qui s'y trouve (0 = pas de camion)
!   ensuite  : la bobine de chaque berce de camion, camion après camion
!   ensuite  : le nombre de destinations connues, puis pour chacune le numéro de la bobine
!              et le rang de son destinataire dans la liste des partenaires
!   ensuite  : les destinataires du train : -1 s'il les prend tous, sinon leur nombre, puis leurs rangs
!   ensuite  : le nombre de bobines tombées, puis pour chacune : la bobine, x, y, et la hauteur
!              de ce sur quoi elle repose (0 si elle est sur le sol nu)
! Les lignes des camions n'existent que si la halle a des places de camion.
! Une bobine s'écrit numéro x 1000 + sort x 100 + état x 10 + taille :
! 12013 est la bobine 12, sans anomalie, cerclée, de taille 3.
! Sorts : 0 rien à signaler, 1 en attente de décision après une anomalie, 2 au rebut.
! États : 0 brute, 1 cerclée, 2 emballée. Tailles : 1 petite, 2 moyenne, 3 grosse.
module stock
  use kinds, only: dp
  use hall, only: hall_t
  use const
  use site
  use config, only: treatment_time
  use partners, only: known, partner_count, serves_train
  implicit none
  private
  public :: stock_t, size_of, number_of, diameter_of, status_of, flag_of
  public :: cradle_zone, cradle_row, cradle_column, cradle_x, cradle_y
  public :: saddle_zone, saddle_row, saddle_column, saddle_x, saddle_y, saddle_left
  public :: wagon_x, wagon_y, wagon_body_x, wagon_of, zone_pitch, is_place, place_xy, rest_top
  public :: truck_x, truck_y, truck_body_x, truck_body_y, truck_of
  public :: floor_count, overlap

  type :: stock_t
    logical  :: train = .false.
    ! La taille de ces listes dépend de la halle : elles sont allouées par "reset".
    integer, allocatable :: wagon(:), cradle(:), saddle(:), post(:)
    integer  :: closed_count = 0              ! zones fermées : un humain y travaille
    real(dp) :: closed(4, max_closed) = 0.0_dp ! par zone fermée : x1, y1, x2, y2
    real(dp) :: clock = 0.0_dp                ! l'horloge de la simulation, en secondes
    real(dp), allocatable :: post_ready(:)     ! par poste : heure de fin du traitement, 0 s'il n'y en a pas
    real(dp) :: crane(2) = 0.0_dp
    ! Les camions. "truck_here" : par place, le rang du partenaire du camion présent, 0 s'il n'y en a pas.
    ! "truck" : la bobine de chaque berce, camion après camion.
    integer, allocatable :: truck_here(:), truck(:)
    ! Les destinations : la bobine numéro dest_coil(n) part chez le partenaire de rang dest_partner(n).
    integer, allocatable :: dest_coil(:), dest_partner(:)
    ! Le train sur la voie : "train_open" s'il prend les bobines de tous les clients livrés par train,
    ! sinon il ne prend que celles des partenaires dont le rang est dans "train_dest".
    logical :: train_open = .true.
    integer, allocatable :: train_dest(:)
    ! Les bobines tombées. Leurs positions sont dans les tableaux du module, plus bas.
    integer, allocatable :: floor(:)
  contains
    procedure :: reset
    procedure :: read_file
    procedure :: fill
    procedure :: coil_at
    procedure :: destination
    procedure :: is_closed
    procedure :: take_refusal
    procedure :: put_refusal
    procedure :: take
    procedure :: put
  end type stock_t

  ! Où sont les bobines tombées : x, y, et la hauteur de ce sur quoi chacune repose.
  ! Ces tableaux sont au niveau du module, et non dans stock_t, pour que les fonctions de
  ! géométrie (place_xy, rest_top), qui ne reçoivent pas le stock, sachent où elles sont.
  ! "protected" : le reste du programme les lit, seule la lecture de l'état les change.
  real(dp), allocatable, public, protected :: floor_x(:), floor_y(:), floor_base(:)

contains

  ! Le nombre de bobines tombées inscrites dans l'état. Une ligne dont la bobine vaut 0 compte :
  ! c'est une bobine déjà ramassée.
  pure function floor_count() result(n)
    integer :: n
    n = 0
    if (allocated(floor_x)) n = size(floor_x)
  end function floor_count

  ! Deux bobines couchées, de diamètres d1 et d2, se recouvrent-elles vues de dessus ?
  pure function overlap(x1, y1, d1, x2, y2, d2) result(yes)
    real(dp), intent(in) :: x1, y1, d1, x2, y2, d2
    logical :: yes
    yes = abs(x1 - x2) < (d1 + d2)/2 .and. abs(y1 - y2) < coil_width
  end function overlap

  ! --- Les bobines ----------------------------------------------------------

  ! Taille (1 à 3), état, numéro et diamètre d'une bobine, d'après son code.
  pure function size_of(code) result(s)
    integer, intent(in) :: code
    integer :: s
    s = min(3, max(1, mod(code, 10)))
  end function size_of

  pure function number_of(code) result(n)
    integer, intent(in) :: code
    integer :: n
    n = code/1000
  end function number_of

  ! Le sort de la bobine après une anomalie : flag_none, flag_blocked ou flag_scrap.
  pure function flag_of(code) result(f)
    integer, intent(in) :: code
    integer :: f
    f = mod(code/100, 10)
  end function flag_of

  pure function status_of(code) result(s)
    integer, intent(in) :: code
    integer :: s
    s = min(status_packed, mod(code/10, 10))
  end function status_of

  ! Le même code, avec un autre état.
  pure function with_status(code, status) result(new)
    integer, intent(in) :: code, status
    integer :: new
    new = code + 10*(status - mod(code/10, 10))
  end function with_status

  pure function diameter_of(code) result(d)
    integer, intent(in) :: code
    real(dp) :: d
    d = coil_diameters(size_of(code))
  end function diameter_of

  ! --- La géométrie des places ----------------------------------------------

  ! Pas entre deux berceaux de la zone z : le diamètre de sa taille, plus le jeu.
  pure function zone_pitch(z) result(p)
    integer, intent(in) :: z
    real(dp) :: p
    p = coil_diameters(zones(z)%size) + cradle_gap
  end function zone_pitch

  ! Les zones n'ont pas toutes le même nombre de rangées ni de colonnes.
  ! Pour retrouver où est la place numéro i, on avance zone par zone en retirant
  ! ce que chaque zone contient. "less" vaut 0 pour les berceaux et 1 pour les creux :
  ! une rangée a un creux de moins que de berceaux.
  pure subroutine locate(i, less, z, r, c)
    integer, intent(in)  :: i, less
    integer, intent(out) :: z, r, c
    integer :: rest, per_row

    rest = i - 1
    do z = 1, zone_count
      per_row = zones(z)%columns - less
      if (rest < zones(z)%rows*per_row) exit
      rest = rest - zones(z)%rows*per_row
    end do
    z = min(z, zone_count)
    per_row = zones(z)%columns - less
    r = rest/per_row + 1
    c = mod(rest, per_row) + 1
  end subroutine locate

  ! Le chemin inverse : numéro de la place en zone z, rangée r, colonne c.
  pure function number_at(z, r, c, less) result(i)
    integer, intent(in) :: z, r, c, less
    integer :: i, n

    i = c + (zones(z)%columns - less)*(r - 1)
    do n = 1, z - 1
      i = i + zones(n)%rows*(zones(n)%columns - less)
    end do
  end function number_at

  ! Zone, rangée et colonne du berceau i.
  pure function cradle_zone(i) result(z)
    integer, intent(in) :: i
    integer :: z, r, c
    call locate(i, 0, z, r, c)
  end function cradle_zone

  pure function cradle_row(i) result(r)
    integer, intent(in) :: i
    integer :: z, r, c
    call locate(i, 0, z, r, c)
  end function cradle_row

  pure function cradle_column(i) result(c)
    integer, intent(in) :: i
    integer :: z, r, c
    call locate(i, 0, z, r, c)
  end function cradle_column

  ! Centre du berceau i, en mètres.
  pure function cradle_x(i) result(x)
    integer, intent(in) :: i
    real(dp) :: x
    integer :: z, r, c
    call locate(i, 0, z, r, c)
    x = zones(z)%x + zone_pitch(z)*(c - 0.5_dp)
  end function cradle_x

  pure function cradle_y(i) result(y)
    integer, intent(in) :: i
    real(dp) :: y
    integer :: z, r, c
    call locate(i, 0, z, r, c)
    y = zones(z)%y + row_pitch*(r - 1)
  end function cradle_y

  ! Zone, rangée et colonne du creux i. Le creux c d'une rangée est entre les berceaux c et c + 1.
  pure function saddle_zone(i) result(z)
    integer, intent(in) :: i
    integer :: z, r, c
    call locate(i, 1, z, r, c)
  end function saddle_zone

  pure function saddle_row(i) result(r)
    integer, intent(in) :: i
    integer :: z, r, c
    call locate(i, 1, z, r, c)
  end function saddle_row

  pure function saddle_column(i) result(c)
    integer, intent(in) :: i
    integer :: z, r, c
    call locate(i, 1, z, r, c)
  end function saddle_column

  ! Le berceau à gauche sous le creux i. Celui de droite est le suivant.
  pure function saddle_left(i) result(cradle)
    integer, intent(in) :: i
    integer :: cradle, z, r, c
    call locate(i, 1, z, r, c)
    cradle = number_at(z, r, c, 0)
  end function saddle_left

  ! Centre du creux i : à mi-chemin entre ses deux berceaux.
  pure function saddle_x(i) result(x)
    integer, intent(in) :: i
    real(dp) :: x
    integer :: z, r, c
    call locate(i, 1, z, r, c)
    x = zones(z)%x + zone_pitch(z)*c
  end function saddle_x

  pure function saddle_y(i) result(y)
    integer, intent(in) :: i
    real(dp) :: y
    integer :: z, r, c
    call locate(i, 1, z, r, c)
    y = zones(z)%y + row_pitch*(r - 1)
  end function saddle_y

  ! Centre du wagon w, le long de la voie.
  pure function wagon_body_x(w) result(x)
    integer, intent(in) :: w
    real(dp) :: x
    x = wagon_first_x + wagon_pitch_x*(w - 1)
  end function wagon_body_x

  ! Le wagon qui porte la berce b. Les berces sont numérotées wagon après wagon.
  pure function wagon_of(b) result(w)
    integer, intent(in) :: b
    integer :: w
    w = (b - 1)/wagon_cradles + 1
  end function wagon_of

  ! Centre de la berce b du train. Les berces se partagent la longueur du wagon.
  pure function wagon_x(b) result(x)
    integer, intent(in) :: b
    real(dp) :: x
    integer :: k
    k = mod(b - 1, wagon_cradles) + 1
    x = wagon_body_x(wagon_of(b)) - wagon_length/2 + (wagon_length/wagon_cradles)*(k - 0.5_dp)
  end function wagon_x

  pure function wagon_y() result(y)
    real(dp) :: y
    y = track_y
  end function wagon_y

  ! Centre du camion t : le plateau est au milieu de sa place.
  pure function truck_body_x(t) result(x)
    integer, intent(in) :: t
    real(dp) :: x
    x = (areas(truck_area(t))%x1 + areas(truck_area(t))%x2)/2
  end function truck_body_x

  pure function truck_body_y(t) result(y)
    integer, intent(in) :: t
    real(dp) :: y
    y = (areas(truck_area(t))%y1 + areas(truck_area(t))%y2)/2
  end function truck_body_y

  ! Le camion qui porte la berce b, et le centre de cette berce.
  pure function truck_of(b) result(t)
    integer, intent(in) :: b
    integer :: t
    t = (b - 1)/truck_cradles + 1
  end function truck_of

  pure function truck_x(b) result(x)
    integer, intent(in) :: b
    real(dp) :: x
    integer :: k
    k = mod(b - 1, truck_cradles) + 1
    x = truck_body_x(truck_of(b)) - truck_length/2 + (truck_length/truck_cradles)*(k - 0.5_dp)
  end function truck_x

  pure function truck_y(b) result(y)
    integer, intent(in) :: b
    real(dp) :: y
    y = truck_body_y(truck_of(b))
  end function truck_y

  ! Cette place existe-t-elle ?
  pure function is_place(kind, index) result(yes)
    character(*), intent(in) :: kind
    integer, intent(in) :: index
    logical :: yes

    select case (kind)
    case ('wagon')
      yes = index >= 1 .and. index <= berth_count
    case ('truck')
      yes = index >= 1 .and. index <= truck_berth_count
    case ('cradle')
      yes = index >= 1 .and. index <= cradle_count
    case ('saddle')
      yes = index >= 1 .and. index <= saddle_count
    case ('post')
      yes = index >= 1 .and. index <= post_count
    case ('floor')
      yes = index >= 1 .and. index <= floor_count()
    case default
      yes = .false.
    end select
  end function is_place

  ! Centre d'une place, en mètres.
  pure subroutine place_xy(kind, index, x, y)
    character(*), intent(in) :: kind
    integer, intent(in)   :: index
    real(dp), intent(out) :: x, y

    select case (kind)
    case ('wagon')
      x = wagon_x(index)
      y = wagon_y()
    case ('truck')
      x = truck_x(index)
      y = truck_y(index)
    case ('cradle')
      x = cradle_x(index)
      y = cradle_y(index)
    case ('post')
      x = posts(index)%x
      y = posts(index)%y
    case ('floor')
      x = floor_x(index)
      y = floor_y(index)
    case default
      x = saddle_x(index)
      y = saddle_y(index)
    end select
  end subroutine place_xy

  ! --- Le contenu -----------------------------------------------------------

  ! Une halle vide, aux dimensions de la configuration lue : pas de train, pas de bobine,
  ! le pont à sa position de départ.
  subroutine reset(self)
    class(stock_t), intent(inout) :: self

    self%train = .false.
    ! "allocate" donne aux listes la taille voulue par la halle ; "source" les remplit.
    if (allocated(self%wagon)) deallocate (self%wagon, self%cradle, self%saddle, self%post, self%post_ready, &
                                           self%truck_here, self%truck, self%dest_coil, self%dest_partner, &
                                           self%train_dest, self%floor)
    allocate (self%wagon(berth_count), self%cradle(cradle_count), self%saddle(saddle_count), self%post(post_count), source=0)
    allocate (self%truck_here(truck_count), self%truck(truck_berth_count), source=0)
    allocate (self%dest_coil(0), self%dest_partner(0), self%train_dest(0), self%floor(0))
    if (allocated(floor_x)) deallocate (floor_x, floor_y, floor_base)
    allocate (floor_x(0), floor_y(0), floor_base(0))
    self%train_open = .true.
    allocate (self%post_ready(post_count), source=0.0_dp)
    self%closed_count = 0
    self%clock = 0.0_dp
    self%crane = crane_home
  end subroutine reset

  subroutine read_file(self, file, ok)
    class(stock_t), intent(inout) :: self
    character(*), intent(in) :: file
    logical, intent(out) :: ok
    integer :: unit, status, present, extra, count, n
    integer, allocatable :: pairs(:, :)
    real(dp), allocatable :: fallen(:, :)

    ok = .false.
    call self%reset()
    open (newunit=unit, file=file, status='old', action='read', iostat=status)
    if (status /= 0) return
    ! Une lecture à format libre passe d'elle-même à la ligne tant qu'il manque des valeurs.
    read (unit, *, iostat=status) present
    if (status == 0) read (unit, *, iostat=status) self%wagon
    if (status == 0) read (unit, *, iostat=status) self%crane
    if (status == 0) read (unit, *, iostat=status) self%cradle
    if (status == 0) read (unit, *, iostat=status) self%saddle
    if (status == 0) read (unit, *, iostat=status) self%post
    ! Les zones fermées sont en fin de fichier. Un fichier qui n'en parle pas n'en a aucune.
    if (status == 0) then
      read (unit, *, iostat=extra) self%closed_count
      if (extra /= 0) self%closed_count = 0
      self%closed_count = min(max(self%closed_count, 0), max_closed)
      if (self%closed_count > 0) read (unit, *, iostat=status) self%closed(:, 1:self%closed_count)
    end if
    ! L'horloge et les traitements en cours viennent ensuite. Un fichier qui s'arrête avant part de zéro.
    if (status == 0) then
      read (unit, *, iostat=extra) self%clock
      if (extra == 0) read (unit, *, iostat=extra) self%post_ready
      if (extra /= 0) then
        self%clock = 0.0_dp
        self%post_ready = 0.0_dp
      end if
      ! Les camions, puis les destinations. Un fichier qui s'arrête avant n'a ni camion ni destination.
      if (extra == 0 .and. truck_count > 0) then
        read (unit, *, iostat=extra) self%truck_here
        if (extra == 0) read (unit, *, iostat=extra) self%truck
        if (extra /= 0) then
          self%truck_here = 0
          self%truck = 0
        end if
      end if
      if (extra == 0) then
        read (unit, *, iostat=extra) count
        if (extra == 0 .and. count > 0) then
          allocate (pairs(2, count))
          read (unit, *, iostat=extra) pairs
          if (extra == 0) then
            self%dest_coil = pairs(1, :)
            self%dest_partner = pairs(2, :)
          end if
        end if
      end if
      ! Les destinataires du train. Un fichier qui s'arrête avant : le train les prend tous.
      if (extra == 0) then
        read (unit, *, iostat=extra) count
        if (extra == 0 .and. count >= 0) then
          self%train_open = .false.
          deallocate (self%train_dest)
          allocate (self%train_dest(count))
          if (count > 0) read (unit, *, iostat=extra) self%train_dest
          if (extra /= 0) self%train_open = .true.
        end if
      end if
      ! Les bobines tombées : la bobine, x, y, la hauteur de ce qui est dessous.
      if (extra == 0) then
        read (unit, *, iostat=extra) count
        if (extra == 0 .and. count > 0) then
          allocate (fallen(4, count))
          read (unit, *, iostat=extra) fallen
          if (extra == 0) then
            ! "nint" arrondit un réel à l'entier le plus proche.
            self%floor = nint(fallen(1, :))
            floor_x = fallen(2, :)
            floor_y = fallen(3, :)
            floor_base = fallen(4, :)
          end if
        end if
      end if
      ! Un rang de partenaire qui n'existe pas vaut "pas de camion".
      do n = 1, truck_count
        if (self%truck_here(n) < 0 .or. self%truck_here(n) > partner_count) self%truck_here(n) = 0
      end do
    end if
    close (unit)
    if (status /= 0) return
    self%train = present /= 0
    ok = .true.
  end subroutine read_file

  ! Le point (x, y) est-il dans une zone fermée ?
  pure function is_closed(self, x, y) result(yes)
    class(stock_t), intent(in) :: self
    real(dp), intent(in) :: x, y
    logical :: yes
    integer :: n

    yes = .false.
    do n = 1, self%closed_count
      if (x >= self%closed(1, n) .and. x <= self%closed(3, n) .and. &
          y >= self%closed(2, n) .and. y <= self%closed(4, n)) yes = .true.
    end do
  end function is_closed

  ! Une place est fermée si son centre est dans une zone fermée.
  pure function place_closed(self, kind, index) result(yes)
    class(stock_t), intent(in) :: self
    character(*), intent(in)   :: kind
    integer, intent(in)        :: index
    logical  :: yes
    real(dp) :: x, y

    call place_xy(kind, index, x, y)
    yes = self%is_closed(x, y)
  end function place_closed

  ! La bobine qui se trouve à cette place (son code), 0 s'il n'y en a pas.
  pure function coil_at(self, kind, index) result(code)
    class(stock_t), intent(in) :: self
    character(*), intent(in)   :: kind
    integer, intent(in)        :: index
    integer :: code

    code = 0
    if (.not. is_place(kind, index)) return
    select case (kind)
    case ('wagon')
      if (self%train) code = self%wagon(index)
    case ('truck')
      if (self%truck_here(truck_of(index)) /= 0) code = self%truck(index)
    case ('cradle')
      code = self%cradle(index)
    case ('saddle')
      code = self%saddle(index)
    case ('post')
      code = self%post(index)
    case ('floor')
      code = self%floor(index)
    end select
  end function coil_at

  ! Une bobine tombée recouvre-t-elle cette place, pour une bobine de diamètre "d" qui y serait ?
  pure function littered(self, kind, index, d) result(yes)
    class(stock_t), intent(in) :: self
    character(*), intent(in)   :: kind
    integer, intent(in)        :: index
    real(dp), intent(in)       :: d
    logical  :: yes
    real(dp) :: x, y
    integer  :: n

    yes = .false.
    if (kind == 'floor') return
    call place_xy(kind, index, x, y)
    do n = 1, floor_count()
      if (self%floor(n) == 0) cycle
      if (overlap(x, y, d, floor_x(n), floor_y(n), diameter_of(self%floor(n)))) yes = .true.
    end do
  end function littered

  ! Le rang du destinataire de la bobine "code" dans la liste des partenaires, 0 s'il n'est pas connu.
  pure function destination(self, code) result(p)
    class(stock_t), intent(in) :: self
    integer, intent(in) :: code
    integer :: p, n

    p = 0
    do n = 1, size(self%dest_coil)
      if (self%dest_coil(n) == number_of(code)) p = self%dest_partner(n)
    end do
    if (p < 1 .or. p > partner_count) p = 0
  end function destination

  ! Pourquoi on ne peut pas prendre la bobine de cette place. Vide si on peut.
  pure function take_refusal(self, kind, index) result(reason)
    class(stock_t), intent(in) :: self
    character(*), intent(in)   :: kind
    integer, intent(in)        :: index
    character(:), allocatable  :: reason
    integer :: z, r, c

    reason = ''
    if (self%coil_at(kind, index) == 0) then
      reason = 'Aucune bobine a prendre a cet endroit.'
      return
    end if
    if (place_closed(self, kind, index)) then
      reason = 'Zone fermee : un humain y travaille.'
      return
    end if
    if (flag_of(self%coil_at(kind, index)) == flag_blocked) then
      reason = 'Bobine en anomalie : un humain doit decider de son sort.'
      return
    end if
    if (littered(self, kind, index, diameter_of(self%coil_at(kind, index)))) then
      reason = 'Une bobine tombee est posee dessus : il faut d''abord la ramasser.'
      return
    end if
    if (kind /= 'cradle') return
    ! Une bobine du SOL ne se prend pas si elle en porte une : creux de gauche ou creux de droite.
    call locate(index, 0, z, r, c)
    if (c > 1) then
      if (self%saddle(number_at(z, r, c - 1, 1)) /= 0) reason = 'Cette bobine en porte une autre.'
    end if
    if (c < zones(z)%columns) then
      if (self%saddle(number_at(z, r, c, 1)) /= 0) reason = 'Cette bobine en porte une autre.'
    end if
  end function take_refusal

  ! Pourquoi on ne peut pas poser la bobine "code" à cette place. Vide si on peut.
  pure function put_refusal(self, kind, index, code) result(reason)
    class(stock_t), intent(in) :: self
    character(*), intent(in)   :: kind
    integer, intent(in)        :: index, code
    character(:), allocatable  :: reason
    integer :: wanted, left, who, to

    reason = ''
    if (.not. is_place(kind, index)) then
      reason = 'Cette place n''existe pas.'
      return
    end if
    if (place_closed(self, kind, index)) then
      reason = 'Zone fermee : un humain y travaille.'
      return
    end if
    if (kind == 'floor') then
      reason = 'On ne pose pas une bobine par terre.'
      return
    end if
    if (littered(self, kind, index, diameter_of(code))) then
      reason = 'Une bobine tombee encombre cette place : il faut d''abord la ramasser.'
      return
    end if
    select case (kind)
    case ('wagon')
      if (.not. self%train) then
        reason = 'Aucun train sur la voie.'
      else if (self%wagon(index) /= 0) then
        reason = 'Cette berce est deja chargee.'
      else if (flag_of(code) == flag_scrap) then
        reason = 'Une bobine au rebut ne part pas sur le train.'
      else if (status_of(code) /= status_packed) then
        reason = 'Seule une bobine emballee peut partir sur le train.'
      else if (self%destination(code) /= 0 .and. .not. serves_train(self%destination(code))) then
        ! Une bobine sans destination connue est acceptée : c'est le cas d'un état écrit à la main.
        reason = 'Le destinataire de cette bobine ne se livre pas par train : ' &
                 //trim(clean(known(self%destination(code))%name))//'.'
      else if (.not. self%train_open .and. .not. any(self%train_dest == self%destination(code))) then
        ! "any" : vrai si au moins un élément de la liste convient.
        reason = 'Ce train ne prend pas les bobines de ce destinataire.'
      end if
    case ('truck')
      who = self%truck_here(truck_of(index))
      to = self%destination(code)
      if (who == 0) then
        reason = 'Aucun camion sur cette place.'
      else if (self%truck(index) /= 0) then
        reason = 'Cette berce est deja chargee.'
      else if (known(who)%kind == 'steelworks') then
        if (flag_of(code) /= flag_scrap) reason = 'Le camion de l''acierie ne prend que des bobines au rebut.'
      else if (flag_of(code) == flag_scrap) then
        reason = 'Une bobine au rebut ne part que par le camion de l''acierie.'
      else if (status_of(code) /= status_packed) then
        reason = 'Seule une bobine emballee peut partir en camion.'
      else if (to /= who) then
        reason = 'Cette bobine n''est pas pour ce camion, qui va chez '//trim(clean(known(who)%name))//'.'
      end if
    case ('post')
      if (self%post(index) /= 0) then
        reason = 'Ce poste est deja occupe.'
      else if (posts(index)%kind == 'scrap' .and. flag_of(code) /= flag_scrap) then
        reason = 'La zone des rebuts ne recoit que des bobines au rebut.'
      else if (flag_of(code) == flag_scrap .and. (posts(index)%kind == 'strapping' .or. posts(index)%kind == 'packing')) then
        reason = 'Une bobine au rebut n''est plus traitee.'
      else if (posts(index)%kind == 'packing' .and. status_of(code) < status_strapped) then
        reason = 'Il faut cercler la bobine avant de l''emballer.'
      end if
    case ('cradle')
      if (self%cradle(index) /= 0) then
        reason = 'Ce berceau est deja occupe.'
      else if (size_of(code) > zones(cradle_zone(index))%size) then
        reason = 'Cette bobine est trop grosse pour cette zone.'
      end if
    case ('saddle')
      wanted = zones(saddle_zone(index))%size
      left = saddle_left(index)
      if (self%saddle(index) /= 0) then
        reason = 'Ce creux est deja occupe.'
      else if (self%cradle(left) == 0 .or. self%cradle(left + 1) == 0) then
        reason = 'Il faut deux bobines au sol pour poser dans un creux.'
      else if (size_of(self%cradle(left)) /= wanted .or. size_of(self%cradle(left + 1)) /= wanted) then
        reason = 'Les deux bobines du dessous doivent etre de la taille de la zone.'
      else if (size_of(code) > wanted) then
        reason = 'Cette bobine est trop grosse pour cette zone.'
      end if
    end select
  end function put_refusal

  ! Retire la bobine d'une place et rend son code.
  subroutine take(self, kind, index, code)
    class(stock_t), intent(inout) :: self
    character(*), intent(in)      :: kind
    integer, intent(in)           :: index
    integer, intent(out)          :: code

    code = self%coil_at(kind, index)
    select case (kind)
    case ('wagon')
      self%wagon(index) = 0
    case ('truck')
      self%truck(index) = 0
    case ('cradle')
      self%cradle(index) = 0
    case ('saddle')
      self%saddle(index) = 0
    case ('post')
      self%post(index) = 0
      self%post_ready(index) = 0.0_dp
    case ('floor')
      self%floor(index) = 0
    end select
  end subroutine take

  ! Pose une bobine à une place, à l'heure de l'horloge.
  ! Sur un poste, le traitement commence : la bobine reçoit son nouvel état, mais le pont ne
  ! pourra la reprendre qu'à "post_ready", quand le traitement sera fini.
  ! Un état ne recule jamais : recercler une bobine emballée la laisse emballée.
  ! "duration" est facultatif : c'est une durée imposée, en secondes, à la place de la durée calculée.
  subroutine put(self, kind, index, code, duration)
    class(stock_t), intent(inout) :: self
    character(*), intent(in)      :: kind
    integer, intent(in)           :: index, code
    real(dp), intent(in), optional :: duration
    real(dp) :: seconds

    select case (kind)
    case ('wagon')
      self%wagon(index) = code
    case ('truck')
      self%truck(index) = code
    case ('cradle')
      self%cradle(index) = code
    case ('saddle')
      self%saddle(index) = code
    case ('post')
      select case (posts(index)%kind)
      case ('packing')
        self%post(index) = with_status(code, status_packed)
      case ('strapping')
        self%post(index) = with_status(code, max(status_of(code), status_strapped))
      case default
        self%post(index) = code                 ! vérification ou rebuts : la bobine ne change pas
      end select
      seconds = treatment_time(index, size_of(code))
      ! "present" dit si l'argument facultatif a été donné. Une durée imposée ne vaut que
      ! sur un poste qui traite, et si elle est positive.
      if (present(duration)) then
        if (duration > 0.0_dp .and. seconds > 0.0_dp) seconds = duration
      end if
      self%post_ready(index) = merge(self%clock + seconds, 0.0_dp, seconds > 0.0_dp)
    end select
  end subroutine put

  ! Altitude du sommet de la bobine "code" quand elle repose à cette place, en mètres.
  pure function rest_top(kind, index, code) result(z)
    character(*), intent(in) :: kind
    integer, intent(in)      :: index, code
    real(dp) :: z, below, above, half

    select case (kind)
    case ('wagon')
      z = wagon_height + diameter_of(code)
    case ('truck')
      z = truck_height + diameter_of(code)
    case ('floor')
      z = floor_base(index) + diameter_of(code)
    case ('cradle', 'post')
      z = diameter_of(code)
    case default
      ! Dans un creux : trois cercles qui se touchent. Les centres des deux bobines du
      ! dessous sont à "below" du sol et écartés d'un pas ; celui du dessus est plus haut
      ! de la racine de (somme des rayons)² - (demi-pas)², par le théorème de Pythagore.
      below = coil_diameters(zones(saddle_zone(index))%size)/2
      above = diameter_of(code)/2
      half = zone_pitch(saddle_zone(index))/2
      z = below + sqrt((below + above)**2 - half**2) + above
    end select
  end function rest_top

  ! Reporte le contenu dans la carte des hauteurs de la halle.
  ! Une bobine couchée occupe son diamètre le long de X et sa largeur le long de Y.
  subroutine fill(self, h)
    class(stock_t), intent(in) :: self
    type(hall_t), intent(inout) :: h
    integer :: i, w, t, code

    call h%clear()
    do i = 1, cradle_count
      code = self%cradle(i)
      if (code /= 0) call h%raise_block(cradle_x(i), cradle_y(i), diameter_of(code), coil_width, diameter_of(code))
    end do
    do i = 1, saddle_count
      code = self%saddle(i)
      if (code /= 0) &
        call h%raise_block(saddle_x(i), saddle_y(i), diameter_of(code), coil_width, rest_top('saddle', i, code))
    end do
    do i = 1, post_count
      code = self%post(i)
      if (code /= 0) call h%raise_block(posts(i)%x, posts(i)%y, diameter_of(code), coil_width, diameter_of(code))
    end do
    do i = 1, self%closed_count
      call h%block_area(self%closed(1, i), self%closed(2, i), self%closed(3, i), self%closed(4, i))
    end do
    ! Les bobines tombées : chacune repose sur ce qu'il y avait dessous.
    do i = 1, floor_count()
      code = self%floor(i)
      if (code /= 0) call h%raise_block(floor_x(i), floor_y(i), diameter_of(code), coil_width, floor_base(i) + diameter_of(code))
    end do
    ! Un camion présent : son plateau, puis ses bobines.
    do t = 1, truck_count
      if (self%truck_here(t) == 0) cycle
      call h%raise_block(truck_body_x(t), truck_body_y(t), truck_length, truck_width, truck_height)
    end do
    do i = 1, truck_berth_count
      code = self%coil_at('truck', i)
      if (code /= 0) call h%raise_block(truck_x(i), truck_y(i), diameter_of(code), coil_width, truck_height + diameter_of(code))
    end do
    if (.not. self%train) return
    do w = 1, wagon_count
      call h%raise_block(wagon_body_x(w), wagon_y(), wagon_length, wagon_width, wagon_height)
    end do
    do i = 1, berth_count
      code = self%wagon(i)
      if (code /= 0) &
        call h%raise_block(wagon_x(i), wagon_y(), diameter_of(code), coil_width, wagon_height + diameter_of(code))
    end do
  end subroutine fill

end module stock
