! Simulateur de halle : un pont roulant charge et décharge un train.
!
!   pont layout                          la géométrie de la halle, en JSON
!   pont unload <état>                   décharge le train dans la halle
!   pont load <état>                     charge le train depuis la halle
!   pont prepare <état>                  cerclage puis emballage des plus anciennes bobines brutes
!   pont clear <état>                    porte les bobines tombées du pont en zone des rebuts
!   pont move <état> <de> n <vers> m [d] une bobine choisie : de et vers valent wagon, cradle, saddle ou post ;
!                                        d, facultatif, impose la durée du traitement en secondes
!   pont config                          les réglages lus dans le fichier de configuration, en JSON
!   pont path <état> x1 y1 x2 y2         un trajet à vide entre deux points
!   pont park <état>                     range le pont à son garage, crochet en haut
!
! <état> est le fichier texte décrit dans stock.f90. La halle est décrite dans site.f90 et
! config/halle.nml, les réglages des traitements dans config.f90.
! Toutes les réponses sont en JSON.
program pont
  use kinds, only: dp
  use site, only: load_site, hall_length, hall_width, hall_top, cell_step, empty_margin, speed => crane_speed
  use hall, only: hall_t
  use stock, only: stock_t, is_place
  use planner, only: plan_check, plan_fall, plan_unload, plan_load, plan_truck, plan_prepare, plan_clear, plan_move, plan_single, &
                     plan_park, print_layout
  use partners, only: load_partners, print_partners
  use json, only: print_error
  use config, only: load_config, print_config
  implicit none

  type(hall_t)  :: h
  type(stock_t) :: st
  character(32)  :: mode
  character(512) :: file
  character(16)  :: from_kind, to_kind
  integer  :: from, to, spot, status, fallen
  real(dp) :: fall_x, fall_y
  character(64) :: word
  real(dp) :: values(4), duration
  logical  :: ok
  character(:), allocatable :: trouble

  ! Tout commence par la halle : elle est relue dans son fichier à chaque lancement.
  call load_site(trouble)
  if (len(trouble) > 0) then
    call print_error(trouble)
    stop
  end if
  call h%init(hall_length, hall_width, hall_top, cell_step, empty_margin)

  mode = ''
  if (command_argument_count() >= 1) call get_command_argument(1, mode)
  if (trim(mode) == 'layout') then
    call print_layout(h, speed)
    stop
  end if

  ! Tout le reste a besoin des réglages des traitements. On les relit aussi à chaque lancement.
  call load_config(trouble)
  if (len(trouble) > 0) then
    call print_error(trouble)
    stop
  end if
  if (trim(mode) == 'config') then
    call print_config()
    stop
  end if

  ! Les partenaires : d'où viennent les bobines, où elles partent.
  call load_partners(trouble)
  if (len(trouble) > 0) then
    call print_error(trouble)
    stop
  end if
  if (trim(mode) == 'partners') then
    call print_partners()
    stop
  end if

  if (command_argument_count() < 2) then
    call print_error('Usage : pont layout | config | partners | unload <etat> | prepare <etat> | clear <etat> | load <etat> ' &
      //'| truck <etat> n | check <etat> ... | fall <etat> ... | move <etat> ... | path <etat> ...')
    stop
  end if
  call get_command_argument(2, file)
  call st%read_file(trim(file), ok)
  if (.not. ok) then
    call print_error('Fichier d''etat illisible.')
    stop
  end if

  select case (trim(mode))
  case ('unload')
    call plan_unload(h, st, speed)
  case ('load')
    call plan_load(h, st, speed)
  case ('truck')
    spot = 0
    status = 1
    if (command_argument_count() >= 3) then
      call get_command_argument(3, word)
      read (word, *, iostat=status) spot
    end if
    if (status == 0) then
      call plan_truck(h, st, speed, spot)
    else
      call print_error('Il faut : truck <etat> n, ou n est le numero de la place de camion.')
    end if
  case ('fall')
    ! fall <etat> taille x y : une bobine de cette taille tombe du pont en (x, y).
    status = 1
    if (command_argument_count() >= 5) then
      call get_command_argument(3, word)
      read (word, *, iostat=status) fallen
      if (status == 0) then
        call get_command_argument(4, word)
        read (word, *, iostat=status) fall_x
      end if
      if (status == 0) then
        call get_command_argument(5, word)
        read (word, *, iostat=status) fall_y
      end if
    end if
    if (status == 0) then
      call plan_fall(st, fallen, fall_x, fall_y)
    else
      call print_error('Il faut : fall <etat> taille x y.')
    end if
  case ('check')
    ! check <etat> <place> n            : peut-on prendre la bobine de cette place ?
    ! check <etat> <place> n <place> m  : la prendre et la poser là, tout de suite.
    from_kind = ''
    to_kind = ''
    from = 0
    to = 0
    status = 1
    if (command_argument_count() >= 4) then
      call get_command_argument(3, from_kind)
      call get_command_argument(4, word)
      read (word, *, iostat=status) from
    end if
    if (status == 0 .and. command_argument_count() >= 6) then
      call get_command_argument(5, to_kind)
      call get_command_argument(6, word)
      read (word, *, iostat=status) to
    end if
    if (status == 0 .and. is_place(trim(from_kind), from)) then
      call plan_check(st, trim(from_kind), from, trim(to_kind), to)
    else
      call print_error('Il faut : check <etat> <place> n [<place> m]. Places : wagon, truck, cradle, saddle, post, floor.')
    end if
  case ('prepare')
    call plan_prepare(h, st, speed)
  case ('clear')
    call plan_clear(h, st, speed)
  case ('park')
    call plan_park(h, st, speed)
  case ('move')
    call read_move(from_kind, from, to_kind, to, duration, ok)
    if (ok) then
      call plan_move(h, st, speed, trim(from_kind), from, trim(to_kind), to, duration)
    else
      call print_error('Il faut : move <etat> <place> n <place> m [duree]. Places : wagon, truck, cradle, saddle, post, floor.')
    end if
  case ('path')
    call read_numbers(values, ok)
    if (ok) then
      call plan_single(h, st, speed, values(1:2), values(3:4))
    else
      call print_error('Il faut quatre nombres : x1 y1 x2 y2.')
    end if
  case default
    call print_error('Commande inconnue.')
  end select

contains

  subroutine read_move(from_kind, from, to_kind, to, duration, ok)
    character(*), intent(out) :: from_kind, to_kind
    integer, intent(out) :: from, to
    real(dp), intent(out) :: duration
    logical, intent(out) :: ok
    character(64) :: text
    integer :: status

    ok = .false.
    from = 0
    to = 0
    from_kind = ''
    to_kind = ''
    duration = 0.0_dp
    if (command_argument_count() < 6) return
    call get_command_argument(3, from_kind)
    call get_command_argument(4, text)
    read (text, *, iostat=status) from
    if (status /= 0) return
    call get_command_argument(5, to_kind)
    call get_command_argument(6, text)
    read (text, *, iostat=status) to
    if (status /= 0) return
    ! La durée imposée est facultative. 0 veut dire : durée calculée.
    if (command_argument_count() >= 7) then
      call get_command_argument(7, text)
      read (text, *, iostat=status) duration
      if (status /= 0 .or. duration < 0.0_dp) return
    end if
    ok = is_kind(from_kind) .and. is_kind(to_kind)
  end subroutine read_move

  pure function is_kind(word) result(yes)
    character(*), intent(in) :: word
    logical :: yes
    yes = word == 'wagon' .or. word == 'truck' .or. word == 'cradle' .or. word == 'saddle' .or. word == 'post' &
          .or. word == 'floor'
  end function is_kind

  subroutine read_numbers(values, ok)
    real(dp), intent(out) :: values(4)
    logical, intent(out)  :: ok
    character(64) :: text
    integer :: n, status

    ok = .false.
    values = 0.0_dp
    if (command_argument_count() < 6) return
    do n = 1, 4
      call get_command_argument(n + 2, text)
      read (text, *, iostat=status) values(n)
      if (status /= 0) return
    end do
    ok = .true.
  end subroutine read_numbers

end program pont
