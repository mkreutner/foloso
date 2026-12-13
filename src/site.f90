! La halle telle que la décrit son fichier de configuration.
!
! Rien de la halle n'est écrit en dur dans le programme : dimensions, vitesses, zones, postes,
! portes viennent d'un fichier "namelist", relu à chaque lancement. Son nom est donné par la
! variable d'environnement FOLOSO_HALL ; à défaut, c'est data/halle.nml.
! Le fichier par défaut, config/halle.nml, en montre toutes les rubriques.
!
! Les valeurs lues sont "protected" : tout le programme les lit, seul ce module les change.
! Les listes (zones, postes...) sont "allocatable" : leur taille n'est connue qu'à la lecture.
module site
  use kinds, only: dp
  use const
  implicit none
  private
  public :: load_site, clean, text

  ! --- La halle ---------------------------------------------------------------
  ! Longueur (X), largeur (Y), hauteur sous crochet (Z) et côté d'une case de la grille, en mètres.
  real(dp), public, protected :: hall_length = 0.0_dp, hall_width = 0.0_dp, hall_top = 0.0_dp
  real(dp), public, protected :: cell_step = 0.0_dp

  ! --- Le pont ----------------------------------------------------------------
  ! Vitesses du pont (X), du chariot (Y) et du levage (Z), en m/s.
  real(dp), public, protected :: crane_speed(3) = 0.0_dp
  ! Garde au-dessus d'un obstacle, à vide. En charge, elle grandit du diamètre de la bobine portée.
  real(dp), public, protected :: empty_margin = 0.0_dp
  ! Le garage du pont, et sa position quand aucun état ne la donne : x et y.
  real(dp), public, protected :: crane_parking(2) = 0.0_dp, crane_home(2) = 0.0_dp
  ! Le coût d'un changement de direction, en secondes. Un changement horizontal lance du
  ! ballant : il coûte cher, et plus cher avec une bobine lourde. Le levage coûte peu.
  real(dp), public, protected :: turn_horizontal_empty = 0.0_dp
  real(dp), public, protected :: turn_horizontal_loaded(3) = 0.0_dp   ! petite, moyenne, grosse
  real(dp), public, protected :: turn_vertical = 0.0_dp

  ! --- Les bobines ------------------------------------------------------------
  ! Largeur (le long de l'axe), et diamètre par taille. Couchée, le diamètre est aussi la hauteur.
  real(dp), public, protected :: coil_width = 0.0_dp
  real(dp), public, protected :: coil_diameters(3) = 0.0_dp

  ! --- Le train ---------------------------------------------------------------
  ! Un wagon porte plusieurs berces, alignées le long de la voie. Une berce reçoit une bobine.
  ! "berth_count" est le nombre de berces du train entier : ce sont elles, les places de pose.
  integer, public, protected  :: wagon_count = 0, wagon_cradles = 0, berth_count = 0
  real(dp), public, protected :: wagon_first_x = 0.0_dp, wagon_pitch_x = 0.0_dp, track_y = 0.0_dp
  real(dp), public, protected :: wagon_height = 0.0_dp, wagon_length = 0.0_dp, wagon_width = 0.0_dp

  ! --- Les camions ------------------------------------------------------------
  ! Une place de camion est une zone de rôle "truck". Tous les camions ont le même plateau :
  ! sa longueur, sa largeur, sa hauteur, et son nombre de berces.
  ! "truck_area" dit quelle zone est la place de chaque camion.
  integer, public, protected  :: truck_count = 0, truck_cradles = 0, truck_berth_count = 0
  real(dp), public, protected :: truck_length = 0.0_dp, truck_width = 0.0_dp, truck_height = 0.0_dp
  integer, allocatable, public, protected :: truck_area(:)

  ! --- Les zones de rangement ---------------------------------------------------
  type(zone_t), allocatable, public, protected :: zones(:)
  integer, public, protected  :: zone_count = 0
  ! Pas entre deux rangées, et jeu entre deux bobines voisines de la taille de la zone.
  real(dp), public, protected :: row_pitch = 0.0_dp, cradle_gap = 0.0_dp
  ! Un berceau est une place au SOL. Un creux est une place au SOL+1, entre deux berceaux voisins.
  integer, public, protected  :: cradle_count = 0, saddle_count = 0

  ! --- Les autres zones, les postes, les portes -----------------------------------
  type(area_t), allocatable, public, protected :: areas(:)
  type(post_t), allocatable, public, protected :: posts(:)
  integer, public, protected :: post_count = 0
  type(door_t), allocatable, public, protected :: doors(:)

contains

  ! Lit la halle. "reason" est vide si tout va bien, sinon il dit ce qui cloche.
  subroutine load_site(reason)
    character(:), allocatable, intent(out) :: reason
    character(1024) :: file
    integer :: unit, status, length

    reason = ''
    call get_environment_variable('FOLOSO_HALL', file, length, status)
    if (status /= 0 .or. length == 0) file = 'data/halle.nml'
    open (newunit=unit, file=trim(file), status='old', action='read', iostat=status)
    if (status /= 0) then
      reason = 'Fichier de la halle introuvable : '//clean(trim(file))
      return
    end if
    ! Une rubrique après l'autre. Chacune s'arrête à la première erreur.
    call read_hall(unit, reason)
    if (len(reason) == 0) call read_crane(unit, reason)
    if (len(reason) == 0) call read_coils(unit, reason)
    if (len(reason) == 0) call read_train(unit, reason)
    if (len(reason) == 0) call read_zones(unit, reason)
    if (len(reason) == 0) call read_areas(unit, reason)
    if (len(reason) == 0) call read_posts(unit, reason)
    if (len(reason) == 0) call read_doors(unit, reason)
    if (len(reason) == 0) call read_truck(unit, reason)
    close (unit)
  end subroutine load_site

  ! Chaque rubrique du fichier a sa procédure. Le principe est toujours le même :
  ! des variables locales portent les noms qu'on lit dans le fichier, une instruction
  ! "namelist" les regroupe, une lecture les remplit, puis on contrôle et on range.
  ! "rewind" remet le fichier au début : les rubriques peuvent être dans n'importe quel ordre.

  subroutine read_hall(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    real(dp) :: length, width, top, cell
    character(256) :: message
    integer :: status
    namelist /hall/ length, width, top, cell

    length = 0.0_dp; width = 0.0_dp; top = 0.0_dp; cell = 0.0_dp
    rewind (unit)
    read (unit, nml=hall, iostat=status, iomsg=message)
    if (status /= 0) then
      reason = unreadable('hall', status, message)
    else if (min(length, width, top, cell) <= 0.0_dp) then
      reason = 'Halle : length, width, top et cell doivent etre positifs.'
    else if (cell > min(length, width, top)) then
      reason = 'Halle : la case (cell) est plus grande que la halle.'
    end if
    hall_length = length; hall_width = width; hall_top = top; cell_step = cell
  end subroutine read_hall

  subroutine read_crane(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    real(dp) :: speed(3), margin, parking(2), home(2), turn_empty, turn_loaded(3)
    character(256) :: message
    integer :: status
    namelist /crane/ speed, margin, parking, home, turn_empty, turn_loaded, turn_vertical

    speed = 0.0_dp; margin = -1.0_dp; parking = -1.0_dp; home = -1.0_dp
    turn_empty = -1.0_dp; turn_loaded = -1.0_dp; turn_vertical = -1.0_dp
    rewind (unit)
    read (unit, nml=crane, iostat=status, iomsg=message)
    if (status /= 0) then
      reason = unreadable('crane', status, message)
    else if (any(speed <= 0.0_dp)) then
      reason = 'Pont : il faut trois vitesses positives (speed).'
    else if (margin < 0.0_dp .or. turn_empty < 0.0_dp .or. any(turn_loaded < 0.0_dp) .or. turn_vertical < 0.0_dp) then
      reason = 'Pont : margin, turn_empty, turn_loaded et turn_vertical sont a donner, sans valeur negative.'
    else if (.not. inside(parking(1), parking(2))) then
      reason = 'Pont : le garage (parking) est hors de la halle.'
    else if (.not. inside(home(1), home(2))) then
      reason = 'Pont : la position de depart (home) est hors de la halle.'
    end if
    crane_speed = speed; empty_margin = margin; crane_parking = parking; crane_home = home
    turn_horizontal_empty = turn_empty; turn_horizontal_loaded = turn_loaded
  end subroutine read_crane

  subroutine read_coils(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    real(dp) :: width, diameters(3)
    character(256) :: message
    integer :: status
    namelist /coils/ width, diameters

    width = 0.0_dp; diameters = 0.0_dp
    rewind (unit)
    read (unit, nml=coils, iostat=status, iomsg=message)
    if (status /= 0) then
      reason = unreadable('coils', status, message)
    else if (width <= 0.0_dp .or. any(diameters <= 0.0_dp)) then
      reason = 'Bobines : width et les trois diameters doivent etre positifs.'
    else if (diameters(1) > diameters(2) .or. diameters(2) > diameters(3)) then
      reason = 'Bobines : les diametres vont du plus petit au plus gros.'
    end if
    coil_width = width; coil_diameters = diameters
  end subroutine read_coils

  subroutine read_train(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    integer  :: wagons, cradles
    real(dp) :: first_x, pitch_x
    character(256) :: message
    integer :: status
    namelist /train/ wagons, cradles, first_x, pitch_x, track_y, wagon_height, wagon_length, wagon_width

    ! Un fichier qui ne dit rien des berces garde une bobine par wagon.
    wagons = 0; cradles = 1; first_x = 0.0_dp; pitch_x = 0.0_dp; track_y = 0.0_dp
    wagon_height = 0.0_dp; wagon_length = 0.0_dp; wagon_width = 0.0_dp
    rewind (unit)
    read (unit, nml=train, iostat=status, iomsg=message)
    if (status /= 0) then
      reason = unreadable('train', status, message)
    else if (wagons < 1) then
      reason = 'Train : il faut au moins un wagon (wagons).'
    else if (min(pitch_x, wagon_height, wagon_length, wagon_width) <= 0.0_dp) then
      reason = 'Train : pitch_x et les dimensions du wagon doivent etre positifs.'
    else if (.not. inside(first_x - wagon_length/2, track_y - wagon_width/2) .or. &
             .not. inside(first_x + pitch_x*(wagons - 1) + wagon_length/2, track_y + wagon_width/2)) then
      reason = 'Train : les wagons sortent de la halle.'
    else if (pitch_x < wagon_length) then
      reason = 'Train : les wagons se chevauchent (pitch_x plus petit que wagon_length).'
    else if (cradles < 1) then
      reason = 'Train : il faut au moins une berce par wagon (cradles).'
    else if (wagon_length/cradles < maxval(coil_diameters)) then
      ! Chaque berce doit loger la plus grosse bobine.
      reason = 'Train : '//text(cradles)//' berces ne tiennent pas sur un wagon de cette longueur.'
    else if (wagon_width < coil_width) then
      reason = 'Train : le wagon est moins large qu''une bobine.'
    end if
    wagon_count = wagons; wagon_cradles = cradles; berth_count = wagons*cradles
    wagon_first_x = first_x; wagon_pitch_x = pitch_x
  end subroutine read_train

  subroutine read_zones(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    type(zone_t) :: zone(max_zones)
    integer  :: count, n, m
    real(dp) :: gap, box(4), other(4)
    character(256) :: message
    integer :: status
    namelist /zone_list/ count, row_pitch, gap, zone

    count = 0; row_pitch = 0.0_dp; gap = -1.0_dp
    rewind (unit)
    read (unit, nml=zone_list, iostat=status, iomsg=message)
    zone_count = 0
    cradle_count = 0
    saddle_count = 0
    if (allocated(zones)) deallocate (zones)
    allocate (zones(0))
    if (status /= 0) then
      reason = unreadable('zone_list', status, message)
    else if (count < 1 .or. count > max_zones) then
      reason = 'Zones : count doit aller de 1 a '//text(max_zones)//'.'
    else if (row_pitch <= 0.0_dp .or. gap < 0.0_dp) then
      reason = 'Zones : row_pitch doit etre positif, et gap ne peut pas etre negatif.'
    end if
    if (len(reason) > 0) return

    cradle_gap = gap
    zones = zone(1:count)                       ! le tableau prend exactement la bonne taille
    zone_count = count
    do n = 1, count
      if (len_trim(zones(n)%name) == 0) then
        reason = 'Zone '//text(n)//' : il lui faut un nom.'
      else if (zones(n)%size < 1 .or. zones(n)%size > 3) then
        reason = 'Zone '//trim(clean(zones(n)%name))//' : la taille va de 1 a 3.'
      else if (zones(n)%rows < 1 .or. zones(n)%columns < 1) then
        reason = 'Zone '//trim(clean(zones(n)%name))//' : il faut au moins une rangee et un berceau.'
      end if
      if (len(reason) > 0) return
      box = zone_box(n)
      if (.not. inside(box(1), box(2)) .or. .not. inside(box(3), box(4))) then
        reason = 'Zone '//trim(clean(zones(n)%name))//' : elle sort de la halle.'
        return
      end if
      do m = 1, n - 1
        other = zone_box(m)
        if (box(1) < other(3) .and. other(1) < box(3) .and. box(2) < other(4) .and. other(2) < box(4)) then
          reason = 'Zones '//trim(clean(zones(m)%name))//' et '//trim(clean(zones(n)%name))//' : elles se recouvrent.'
          return
        end if
      end do
    end do
    cradle_count = sum(zones%rows*zones%columns)
    saddle_count = sum(zones%rows*(zones%columns - 1))
  end subroutine read_zones

  subroutine read_areas(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    type(area_t) :: area(max_areas)
    integer :: count, n
    character(256) :: message
    integer :: status
    namelist /area_list/ count, area

    count = 0
    rewind (unit)
    read (unit, nml=area_list, iostat=status, iomsg=message)
    if (allocated(areas)) deallocate (areas)
    allocate (areas(0))
    if (status /= 0) then
      reason = unreadable('area_list', status, message)
    else if (count < 0 .or. count > max_areas) then
      reason = 'Autres zones : count doit aller de 0 a '//text(max_areas)//'.'
    end if
    if (len(reason) > 0) return
    areas = area(1:count)
    do n = 1, count
      select case (areas(n)%kind)
      case ('strapping', 'packing', 'check', 'scrap', 'truck')
      case default
        reason = 'Autre zone '//text(n)//' : role inconnu. Roles : strapping, packing, check, scrap, truck.'
        return
      end select
      if (areas(n)%x1 >= areas(n)%x2 .or. areas(n)%y1 >= areas(n)%y2 .or. &
          .not. inside(areas(n)%x1, areas(n)%y1) .or. .not. inside(areas(n)%x2, areas(n)%y2)) then
        reason = 'Autre zone '//trim(clean(areas(n)%name))//' : ses coins sont mal places ou hors de la halle.'
        return
      end if
    end do
  end subroutine read_areas

  subroutine read_posts(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    type(post_t) :: post(max_posts)
    integer :: count, n
    character(256) :: message
    integer :: status
    namelist /post_list/ count, post

    count = 0
    rewind (unit)
    read (unit, nml=post_list, iostat=status, iomsg=message)
    post_count = 0
    if (allocated(posts)) deallocate (posts)
    allocate (posts(0))
    if (status /= 0) then
      reason = unreadable('post_list', status, message)
    else if (count < 0 .or. count > max_posts) then
      reason = 'Postes : count doit aller de 0 a '//text(max_posts)//'.'
    end if
    if (len(reason) > 0) return
    posts = post(1:count)
    post_count = count
    do n = 1, count
      select case (posts(n)%kind)
      case ('strapping', 'packing', 'check', 'scrap')
      case default
        reason = 'Poste '//text(n)//' : role inconnu. Roles : strapping, packing, check, scrap.'
        return
      end select
      if (.not. inside(posts(n)%x, posts(n)%y)) then
        reason = 'Poste '//text(n)//' : il est hors de la halle.'
        return
      end if
    end do
  end subroutine read_posts

  subroutine read_doors(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    type(door_t) :: door(max_doors)
    integer :: count, n
    character(256) :: message
    integer :: status
    namelist /door_list/ count, door

    count = 0
    rewind (unit)
    read (unit, nml=door_list, iostat=status, iomsg=message)
    if (allocated(doors)) deallocate (doors)
    allocate (doors(0))
    if (status /= 0) then
      reason = unreadable('door_list', status, message)
    else if (count < 0 .or. count > max_doors) then
      reason = 'Portes : count doit aller de 0 a '//text(max_doors)//'.'
    end if
    if (len(reason) > 0) return
    doors = door(1:count)
    do n = 1, count
      select case (doors(n)%kind)
      case ('track', 'truck', 'people')
      case default
        reason = 'Porte '//text(n)//' : role inconnu. Roles : track, truck, people.'
        return
      end select
      if (.not. inside(doors(n)%x, doors(n)%y) .or. doors(n)%width <= 0.0_dp) then
        reason = 'Porte '//trim(clean(doors(n)%name))//' : elle est hors de la halle, ou sa largeur est nulle.'
        return
      end if
    end do
  end subroutine read_doors

  ! Ce qu'on dit quand une rubrique ne se lit pas : elle manque, ou une valeur est mal écrite.
  function unreadable(group, status, message) result(reason)
    character(*), intent(in) :: group, message
    integer, intent(in) :: status
    character(:), allocatable :: reason

    ! "is_iostat_end" dit si la lecture a buté sur la fin du fichier : la rubrique n'y est pas.
    if (is_iostat_end(status)) then
      reason = 'Halle : la rubrique '//group//' manque dans le fichier.'
    else
      reason = 'Halle, rubrique '//group//' illisible : '//clean(trim(message))
    end if
  end function unreadable

  ! Les camions. La rubrique "truck" décrit le plateau ; les places viennent des zones de rôle "truck".
  ! Une halle sans place de camion n'a pas besoin de cette rubrique.
  subroutine read_truck(unit, reason)
    integer, intent(in) :: unit
    character(:), allocatable, intent(inout) :: reason
    integer  :: cradles, n
    real(dp) :: length, width, height
    character(256) :: message
    integer :: status
    namelist /truck/ cradles, length, width, height

    ! "pack" garde les numéros des zones dont le rôle est "truck".
    truck_area = pack([(n, n=1, size(areas))], areas%kind == 'truck')
    truck_count = size(truck_area)
    truck_cradles = 0; truck_berth_count = 0
    if (truck_count == 0) return

    cradles = 0; length = 0.0_dp; width = 0.0_dp; height = 0.0_dp
    rewind (unit)
    read (unit, nml=truck, iostat=status, iomsg=message)
    if (status /= 0) then
      reason = unreadable('truck', status, message)
    else if (cradles < 1) then
      reason = 'Camion : il faut au moins une berce (cradles).'
    else if (min(length, width, height) <= 0.0_dp) then
      reason = 'Camion : length, width et height doivent etre positifs.'
    else if (length/cradles < maxval(coil_diameters)) then
      reason = 'Camion : '//text(cradles)//' berces ne tiennent pas sur un plateau de cette longueur.'
    else if (width < coil_width) then
      reason = 'Camion : le plateau est moins large qu''une bobine.'
    else
      do n = 1, truck_count
        if (length > areas(truck_area(n))%x2 - areas(truck_area(n))%x1 .or. &
            width > areas(truck_area(n))%y2 - areas(truck_area(n))%y1) then
          reason = 'Camion : le plateau ne tient pas sur la place '//trim(clean(areas(truck_area(n))%name))//'.'
          exit
        end if
      end do
    end if
    truck_cradles = cradles; truck_berth_count = truck_count*cradles
    truck_length = length; truck_width = width; truck_height = height
  end subroutine read_truck

  ! Le rectangle d'une zone de rangement : x1, y1, x2, y2.
  pure function zone_box(n) result(box)
    integer, intent(in) :: n
    real(dp) :: box(4)

    box(1) = zones(n)%x
    box(2) = zones(n)%y - row_pitch/2
    box(3) = zones(n)%x + zones(n)%columns*(coil_diameters(zones(n)%size) + cradle_gap)
    box(4) = zones(n)%y + (zones(n)%rows - 0.5_dp)*row_pitch
  end function zone_box

  ! Le point (x, y) est-il dans la halle ?
  pure function inside(x, y) result(yes)
    real(dp), intent(in) :: x, y
    logical :: yes
    yes = x >= 0.0_dp .and. x <= hall_length .and. y >= 0.0_dp .and. y <= hall_width
  end function inside

  ! Un entier écrit en texte, sans espaces.
  pure function text(n) result(digits)
    integer, intent(in) :: n
    character(:), allocatable :: digits
    character(12) :: buffer

    write (buffer, '(i0)') n
    digits = trim(buffer)
  end function text

  ! Retire d'un texte ce qui casserait le JSON : guillemets, barres obliques inverses, caractères de contrôle.
  pure function clean(text_in) result(safe)
    character(*), intent(in) :: text_in
    character(len(text_in)) :: safe
    integer :: n

    safe = text_in
    do n = 1, len(text_in)
      if (text_in(n:n) == '"' .or. text_in(n:n) == '\' .or. iachar(text_in(n:n)) < 32) safe(n:n) = ' '
    end do
  end function clean

end module site
