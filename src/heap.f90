! Tas binaire : il rend toujours l'élément de plus petite clé.
! C'est lui qui fait la vitesse d'un A*.
module heap
  use kinds, only: dp
  implicit none
  private
  public :: heap_t

  type :: heap_t
    integer :: count = 0
    real(dp), allocatable :: key(:)
    integer, allocatable  :: id(:)
  contains
    procedure :: push
    procedure :: pop
    procedure :: is_empty
  end type heap_t

contains

  pure function is_empty(self) result(empty)
    class(heap_t), intent(in) :: self
    logical :: empty
    empty = self%count == 0
  end function is_empty

  subroutine push(self, key, id)
    class(heap_t), intent(inout) :: self
    real(dp), intent(in) :: key
    integer, intent(in)  :: id
    integer :: child, parent

    call grow(self)
    self%count = self%count + 1
    child = self%count
    ! On remonte la nouvelle entrée tant que son parent est plus grand.
    do while (child > 1)
      parent = child/2
      if (self%key(parent) <= key) exit
      self%key(child) = self%key(parent)
      self%id(child) = self%id(parent)
      child = parent
    end do
    self%key(child) = key
    self%id(child) = id
  end subroutine push

  subroutine pop(self, key, id)
    class(heap_t), intent(inout) :: self
    real(dp), intent(out) :: key
    integer, intent(out)  :: id
    real(dp) :: last_key
    integer  :: last_id, parent, child

    key = self%key(1)
    id = self%id(1)
    last_key = self%key(self%count)
    last_id = self%id(self%count)
    self%count = self%count - 1
    ! On redescend la dernière entrée depuis la racine.
    parent = 1
    do
      child = 2*parent
      if (child > self%count) exit
      if (child < self%count) then
        if (self%key(child + 1) < self%key(child)) child = child + 1
      end if
      if (last_key <= self%key(child)) exit
      self%key(parent) = self%key(child)
      self%id(parent) = self%id(child)
      parent = child
    end do
    if (self%count > 0) then
      self%key(parent) = last_key
      self%id(parent) = last_id
    end if
  end subroutine pop

  ! Double la place quand le tas est plein.
  subroutine grow(self)
    type(heap_t), intent(inout) :: self
    real(dp), allocatable :: key(:)
    integer, allocatable  :: id(:)
    integer :: capacity

    if (.not. allocated(self%key)) then
      allocate (self%key(1024), self%id(1024))
      return
    end if
    capacity = size(self%key)
    if (self%count < capacity) return
    allocate (key(2*capacity), id(2*capacity))
    key(1:capacity) = self%key
    id(1:capacity) = self%id
    call move_alloc(key, self%key)
    call move_alloc(id, self%id)
  end subroutine grow

end module heap
