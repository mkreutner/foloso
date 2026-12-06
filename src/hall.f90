! La halle : une grille de cases cubiques et, pour chaque case au sol,
! la hauteur de ce qui s'y trouve (pile de bobines, convoyeur, camion).
module hall
  use kinds, only: dp
  implicit none
  private
  public :: hall_t

  type :: hall_t
    integer  :: nx = 0, ny = 0, nz = 0     ! nombre de cases le long de X, Y, Z
    real(dp) :: step = 0.5_dp              ! côté d'une case, en mètres
    real(dp) :: margin = 0.5_dp            ! garde au-dessus d'un obstacle, en mètres
    real(dp), allocatable :: height(:, :)  ! hauteur de l'obstacle par case au sol, en mètres
    logical, allocatable  :: blocked(:, :) ! vrai si la case est dans une zone fermée au pont
  contains
    procedure :: init
    procedure :: add_pile
    procedure :: set_block
    procedure :: raise_block
    procedure :: block_area
    procedure :: clear
    procedure :: is_free
    procedure :: cell
    procedure :: altitude
    procedure :: lowest_free
  end type hall_t

contains

  ! Halle vide de length x width x top mètres.
  subroutine init(self, length, width, top, step, margin)
    class(hall_t), intent(inout) :: self
    real(dp), intent(in) :: length, width, top, step, margin

    self%step = step
    self%margin = margin
    self%nx = nint(length/step)
    self%ny = nint(width/step)
    self%nz = nint(top/step) + 1
    if (allocated(self%height)) deallocate (self%height, self%blocked)
    allocate (self%height(self%nx, self%ny), source=0.0_dp)
    allocate (self%blocked(self%nx, self%ny), source=.false.)
  end subroutine init

  ! Pose un obstacle rectangulaire : coin (x, y), dimensions (dx, dy), hauteur h, en mètres.
  subroutine add_pile(self, x, y, dx, dy, h)
    class(hall_t), intent(inout) :: self
    real(dp), intent(in) :: x, y, dx, dy, h
    integer :: i1, i2, j1, j2

    i1 = max(1, floor(x/self%step) + 1)
    i2 = min(self%nx, ceiling((x + dx)/self%step))
    j1 = max(1, floor(y/self%step) + 1)
    j2 = min(self%ny, ceiling((y + dy)/self%step))
    if (i1 > i2 .or. j1 > j2) return
    self%height(i1:i2, j1:j2) = max(self%height(i1:i2, j1:j2), h)
  end subroutine add_pile

  ! Fixe la hauteur d'un rectangle centré en (x, y), de dimensions (dx, dy), en mètres.
  subroutine set_block(self, x, y, dx, dy, h)
    class(hall_t), intent(inout) :: self
    real(dp), intent(in) :: x, y, dx, dy, h
    integer :: i1, i2, j1, j2

    i1 = max(1, floor((x - dx/2)/self%step) + 1)
    i2 = min(self%nx, ceiling((x + dx/2)/self%step))
    j1 = max(1, floor((y - dy/2)/self%step) + 1)
    j2 = min(self%ny, ceiling((y + dy/2)/self%step))
    if (i1 > i2 .or. j1 > j2) return
    self%height(i1:i2, j1:j2) = h
  end subroutine set_block

  ! Comme set_block, mais ne fait que monter : la hauteur déjà là est gardée si elle est plus grande.
  subroutine raise_block(self, x, y, dx, dy, h)
    class(hall_t), intent(inout) :: self
    real(dp), intent(in) :: x, y, dx, dy, h
    integer :: i1, i2, j1, j2

    i1 = max(1, floor((x - dx/2)/self%step) + 1)
    i2 = min(self%nx, ceiling((x + dx/2)/self%step))
    j1 = max(1, floor((y - dy/2)/self%step) + 1)
    j2 = min(self%ny, ceiling((y + dy/2)/self%step))
    if (i1 > i2 .or. j1 > j2) return
    self%height(i1:i2, j1:j2) = max(self%height(i1:i2, j1:j2), h)
  end subroutine raise_block

  ! Vide la halle.
  subroutine clear(self)
    class(hall_t), intent(inout) :: self
    self%height = 0.0_dp
    self%blocked = .false.
  end subroutine clear

  ! Interdit au pont toutes les cases du rectangle (x1, y1) - (x2, y2), à toute hauteur.
  subroutine block_area(self, x1, y1, x2, y2)
    class(hall_t), intent(inout) :: self
    real(dp), intent(in) :: x1, y1, x2, y2
    integer :: i1, i2, j1, j2

    i1 = max(1, floor(x1/self%step) + 1)
    i2 = min(self%nx, ceiling(x2/self%step))
    j1 = max(1, floor(y1/self%step) + 1)
    j2 = min(self%ny, ceiling(y2/self%step))
    if (i1 > i2 .or. j1 > j2) return
    self%blocked(i1:i2, j1:j2) = .true.
  end subroutine block_area

  ! Altitude du centre de la couche k, en mètres. La couche 1 est au sol.
  pure function altitude(self, k) result(z)
    class(hall_t), intent(in) :: self
    integer, intent(in) :: k
    real(dp) :: z
    z = (k - 1)*self%step
  end function altitude

  ! Une case est libre si elle est dans la halle et au-dessus de l'obstacle, garde comprise.
  pure function is_free(self, i, j, k) result(free)
    class(hall_t), intent(in) :: self
    integer, intent(in) :: i, j, k
    logical :: free

    free = .false.
    if (i < 1 .or. i > self%nx) return
    if (j < 1 .or. j > self%ny) return
    if (k < 1 .or. k > self%nz) return
    if (self%blocked(i, j)) return               ! zone fermée : interdite à toute hauteur
    if (self%height(i, j) <= 0.0_dp) then
      free = .true.
    else
      free = self%altitude(k) >= self%height(i, j) + self%margin - 1.0e-9_dp
    end if
  end function is_free

  ! Couche la plus basse où le crochet peut se tenir au-dessus de la case (i, j).
  ! Rend 0 si la pile monte trop haut.
  pure function lowest_free(self, i, j) result(k)
    class(hall_t), intent(in) :: self
    integer, intent(in) :: i, j
    integer :: k

    do k = 1, self%nz
      if (self%is_free(i, j, k)) return
    end do
    k = 0
  end function lowest_free

  ! Case qui contient le point (x, y, z), en mètres.
  pure function cell(self, x, y, z) result(c)
    class(hall_t), intent(in) :: self
    real(dp), intent(in) :: x, y, z
    integer :: c(3)

    c(1) = min(self%nx, max(1, floor(x/self%step) + 1))
    c(2) = min(self%ny, max(1, floor(y/self%step) + 1))
    c(3) = min(self%nz, max(1, nint(z/self%step) + 1))
  end function cell

end module hall
