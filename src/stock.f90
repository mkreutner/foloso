! Le contenu de la halle : les emplacements au sol, le train et ses wagons.
! L'état arrive par un fichier texte écrit par le serveur :
!   ligne 1      : 1 si un train est sur la voie, 0 sinon
!   ligne 2      : la bobine de chaque wagon (0 = wagon vide)
!   ligne 3      : la position du pont, x et y en mètres
!   lignes 4...  : par emplacement, ses trois bobines de bas en haut (0 = rien)
! Une bobine s'écrit numéro x 10 + taille : 123 est la bobine 12, de taille 3.
! Tailles : 1 petite, 2 moyenne, 3 grosse.
module stock
  use kinds, only: dp
  use hall, only: hall_t
  use const
  implicit none
  private
  public :: stock_t, size_of, number_of, height_of
  public :: slot_x, slot_y, wagon_x, wagon_y

  type :: stock_t
    logical  :: train = .false.
    integer  :: wagon(wagon_count) = 0
    integer  :: slot(levels, slot_count) = 0
    real(dp) :: crane(2) = crane_home
  contains
    procedure :: read_file
    procedure :: fill
    procedure :: count_in
    procedure :: top_of
    procedure :: pile_height
  end type stock_t

contains

  ! Taille (1 à 3), numéro et hauteur d'une bobine, d'après son code.
  pure function size_of(code) result(s)
    integer, intent(in) :: code
    integer :: s
    s = min(3, max(1, mod(code, 10)))
  end function size_of

  pure function number_of(code) result(n)
    integer, intent(in) :: code
    integer :: n
    n = code/10
  end function number_of

  pure function height_of(code) result(z)
    integer, intent(in) :: code
    real(dp) :: z
    z = coil_heights(size_of(code))
  end function height_of

  ! Centre de l'emplacement s, en mètres. Douze colonnes, cinq rangées.
  pure function slot_x(s) result(x)
    integer, intent(in) :: s
    real(dp) :: x
    x = slot_first_x + slot_pitch_x*mod(s - 1, columns)
  end function slot_x

  pure function slot_y(s) result(y)
    integer, intent(in) :: s
    real(dp) :: y
    y = slot_first_y + slot_pitch_y*((s - 1)/columns)
  end function slot_y

  ! Centre du wagon w. La voie longe le bas de la halle.
  pure function wagon_x(w) result(x)
    integer, intent(in) :: w
    real(dp) :: x
    x = wagon_first_x + wagon_pitch_x*(w - 1)
  end function wagon_x

  pure function wagon_y() result(y)
    real(dp) :: y
    y = track_y
  end function wagon_y

  subroutine read_file(self, file, ok)
    class(stock_t), intent(inout) :: self
    character(*), intent(in) :: file
    logical, intent(out) :: ok
    integer :: unit, status, present, s

    ok = .false.
    open (newunit=unit, file=file, status='old', action='read', iostat=status)
    if (status /= 0) return
    read (unit, *, iostat=status) present
    if (status == 0) read (unit, *, iostat=status) self%wagon
    if (status == 0) read (unit, *, iostat=status) self%crane
    do s = 1, slot_count
      if (status == 0) read (unit, *, iostat=status) self%slot(:, s)
    end do
    close (unit)
    if (status /= 0) return
    self%train = present /= 0
    ok = .true.
  end subroutine read_file

  pure function count_in(self, s) result(n)
    class(stock_t), intent(in) :: self
    integer, intent(in) :: s
    integer :: n
    n = count(self%slot(:, s) /= 0)
  end function count_in

  ! La bobine du dessus de l'emplacement s, 0 s'il est vide.
  pure function top_of(self, s) result(coil)
    class(stock_t), intent(in) :: self
    integer, intent(in) :: s
    integer :: coil, n
    coil = 0
    n = self%count_in(s)
    if (n > 0) coil = self%slot(n, s)
  end function top_of

  ! Hauteur de la pile de l'emplacement s, en mètres.
  pure function pile_height(self, s) result(z)
    class(stock_t), intent(in) :: self
    integer, intent(in) :: s
    real(dp) :: z
    integer  :: n
    z = 0.0_dp
    do n = 1, levels
      if (self%slot(n, s) /= 0) z = z + height_of(self%slot(n, s))
    end do
  end function pile_height

  ! Reporte le contenu dans la carte des hauteurs de la halle.
  subroutine fill(self, h)
    class(stock_t), intent(in) :: self
    type(hall_t), intent(inout) :: h
    integer :: s, w

    call h%clear()
    do s = 1, slot_count
      if (self%count_in(s) > 0) &
        call h%set_block(slot_x(s), slot_y(s), coil_size, coil_size, self%pile_height(s))
    end do
    if (.not. self%train) return
    do w = 1, wagon_count
      call h%set_block(wagon_x(w), wagon_y(), wagon_length, wagon_width, wagon_height)
      if (self%wagon(w) /= 0) &
        call h%set_block(wagon_x(w), wagon_y(), coil_size, coil_size, wagon_height + height_of(self%wagon(w)))
    end do
  end subroutine fill

end module stock
