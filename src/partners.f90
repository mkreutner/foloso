! Les partenaires : ceux d'où viennent les bobines, et ceux vers qui elles partent.
!
! Ils sont dans un fichier "namelist", comme la halle :
!
!   &partner_list
!     count = 3
!     partner(1) = 'supplier', 'Laminoir du Nord', .true.,  .false.
!     partner(2) = 'client',   'Tolerie Martin',   .true.,  .true.
!     partner(3) = 'site',     'Site de la Vallee', .false., .true.
!   /
!
! Pour chacun : son rôle, son nom, puis deux valeurs logiques : se sert-il par train ? par camion ?
! Les rôles et leurs règles :
!   supplier    un fournisseur : ses bobines arrivent par train ;
!   client      un client : par train, par camion, ou les deux ;
!   site        un autre site : par camion seulement ;
!   steelworks  l'aciérie, qui reprend les rebuts : par camion seulement.
!
! Le nom du fichier vient de la variable d'environnement FOLOSO_PARTNERS ;
! à défaut, c'est data/partenaires.nml.
! Dans le fichier d'état, un partenaire est désigné par son rang dans cette liste ; 0 veut dire aucun.
module partners
  use const, only: partner_t, max_partners
  use site, only: clean, text
  implicit none
  private
  public :: load_partners, print_partners, serves_train

  ! "protected" : le reste du programme lit ces valeurs, seul ce module les change.
  ! La liste s'appelle "known" : le nom partner_list est déjà pris par la rubrique du fichier.
  type(partner_t), allocatable, public, protected :: known(:)
  integer, public, protected :: partner_count = 0

contains

  ! Lit le fichier des partenaires. "reason" est vide si tout va bien, sinon il dit ce qui cloche.
  subroutine load_partners(reason)
    character(:), allocatable, intent(out) :: reason
    type(partner_t) :: partner(max_partners)
    character(1024) :: file, message
    integer :: unit, status, length, count, n, m
    namelist /partner_list/ count, partner

    reason = ''
    partner_count = 0
    if (allocated(known)) deallocate (known)
    allocate (known(0))
    call get_environment_variable('FOLOSO_PARTNERS', file, length, status)
    if (status /= 0 .or. length == 0) file = 'data/partenaires.nml'
    open (newunit=unit, file=trim(file), status='old', action='read', iostat=status)
    if (status /= 0) then
      reason = 'Fichier des partenaires introuvable : '//clean(trim(file))
      return
    end if
    count = 0
    read (unit, nml=partner_list, iostat=status, iomsg=message)
    close (unit)
    if (status /= 0) then
      ! "is_iostat_end" : la lecture a buté sur la fin du fichier, la rubrique n'y est pas.
      if (is_iostat_end(status)) then
        reason = 'Partenaires : la rubrique partner_list manque dans le fichier.'
      else
        reason = 'Fichier des partenaires illisible : '//clean(trim(message))
      end if
      return
    end if
    if (count < 1 .or. count > max_partners) then
      reason = 'Partenaires : count doit aller de 1 a '//text(max_partners)//'.'
      return
    end if
    do n = 1, count
      if (len_trim(partner(n)%name) == 0) then
        reason = 'Partenaire '//text(n)//' : il lui faut un nom.'
        return
      end if
      do m = 1, n - 1
        if (partner(m)%name == partner(n)%name) then
          reason = 'Partenaires : le nom '//trim(clean(partner(n)%name))//' est donne deux fois.'
          return
        end if
      end do
      select case (partner(n)%kind)
      case ('supplier')
        if (.not. partner(n)%train) reason = ' : un fournisseur livre par train.'
      case ('client')
        if (.not. (partner(n)%train .or. partner(n)%truck)) reason = ' : il faut le train, le camion, ou les deux.'
      case ('site')
        if (partner(n)%train .or. .not. partner(n)%truck) reason = ' : un autre site se sert par camion seulement.'
      case ('steelworks')
        if (partner(n)%train .or. .not. partner(n)%truck) reason = ' : l''acierie se sert par camion seulement.'
      case default
        reason = ' : role inconnu. Roles : supplier, client, site, steelworks.'
      end select
      if (len(reason) > 0) then
        reason = 'Partenaire '//trim(clean(partner(n)%name))//reason
        return
      end if
    end do
    partner_count = count
    known = partner(1:count)
  end subroutine load_partners

  ! Le partenaire de rang p se sert-il par train ? Un rang inconnu : non.
  pure function serves_train(p) result(yes)
    integer, intent(in) :: p
    logical :: yes
    yes = .false.
    if (p >= 1 .and. p <= partner_count) yes = known(p)%train
  end function serves_train

  ! La liste des partenaires, en JSON.
  subroutine print_partners()
    integer :: n

    print '(a)', '{"ok":true,"partners":['
    do n = 1, partner_count
      print '(a)', '{"kind":"'//trim(known(n)%kind)//'","name":"'//trim(clean(known(n)%name))//'",' &
        //'"train":'//merge('true ', 'false', known(n)%train)//',"truck":' &
        //merge('true ', 'false', known(n)%truck)//'}'//merge(',', ' ', n < partner_count)
    end do
    print '(a)', ']}'
  end subroutine print_partners

end module partners
