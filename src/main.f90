! Simulateur de halle : un pont roulant charge et décharge un train.
!
!   pont layout                          la géométrie de la halle, en JSON
!   pont unload <état>                   décharge le train dans la halle
!   pont load <état>                     charge le train depuis la halle
!   pont prepare <état>                  cerclage puis emballage des plus anciennes bobines brutes
!   pont move <état> <de> n <vers> m     une bobine choisie : de et vers valent wagon, cradle, saddle ou post
!   pont path <état> x1 y1 x2 y2         un trajet à vide entre deux points
!
! <état> est le fichier texte décrit dans stock.f90. Toutes les réponses sont en JSON.
program pont
  use kinds, only: dp
  use const, only: hall_length, hall_width, hall_top, cell_step, empty_margin, speed => crane_speed
  use hall, only: hall_t
  use stock, only: stock_t
  use planner, only: plan_unload, plan_load, plan_prepare, plan_move, plan_single, print_layout
  use json, only: print_error
  implicit none

  type(hall_t)  :: h
  type(stock_t) :: st
  character(32)  :: mode
  character(512) :: file
  character(16)  :: from_kind, to_kind
  integer  :: from, to
  real(dp) :: values(4)
  logical  :: ok

  call h%init(hall_length, hall_width, hall_top, cell_step, empty_margin)

  mode = ''
  if (command_argument_count() >= 1) call get_command_argument(1, mode)
  if (trim(mode) == 'layout') then
    call print_layout(h, speed)
    stop
  end if

  if (command_argument_count() < 2) then
    call print_error('Usage : pont layout | unload <etat> | load <etat> | move <etat> ... | path <etat> ...')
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
  case ('prepare')
    call plan_prepare(h, st, speed)
  case ('move')
    call read_move(from_kind, from, to_kind, to, ok)
    if (ok) then
      call plan_move(h, st, speed, trim(from_kind), from, trim(to_kind), to)
    else
      call print_error('Il faut : move <etat> <wagon|cradle|saddle|post> n <wagon|cradle|saddle|post> m.')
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

  subroutine read_move(from_kind, from, to_kind, to, ok)
    character(*), intent(out) :: from_kind, to_kind
    integer, intent(out) :: from, to
    logical, intent(out) :: ok
    character(64) :: text
    integer :: status

    ok = .false.
    from = 0
    to = 0
    from_kind = ''
    to_kind = ''
    if (command_argument_count() < 6) return
    call get_command_argument(3, from_kind)
    call get_command_argument(4, text)
    read (text, *, iostat=status) from
    if (status /= 0) return
    call get_command_argument(5, to_kind)
    call get_command_argument(6, text)
    read (text, *, iostat=status) to
    if (status /= 0) return
    ok = is_kind(from_kind) .and. is_kind(to_kind)
  end subroutine read_move

  pure function is_kind(word) result(yes)
    character(*), intent(in) :: word
    logical :: yes
    yes = word == 'wagon' .or. word == 'cradle' .or. word == 'saddle' .or. word == 'post'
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
