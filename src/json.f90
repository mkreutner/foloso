! Sorties JSON sur la sortie standard, pour le serveur web.
module json
  use kinds, only: dp
  implicit none
  private
  public :: num, print_error

contains

  ! Un réel écrit comme JSON l'attend : "0.500", jamais ".500".
  pure function num(x) result(text)
    real(dp), intent(in) :: x
    character(:), allocatable :: text
    character(24) :: buffer

    write (buffer, '(f20.3)') x
    text = trim(adjustl(buffer))
  end function num

  subroutine print_error(reason)
    character(*), intent(in) :: reason
    print '(a)', '{"ok":false,"reason":"'//reason//'"}'
  end subroutine print_error

end module json
