! Les réglages qu'on peut changer sans recompiler : la durée des traitements.
!
! Ils sont dans un fichier "namelist", un format que le Fortran lit tout seul :
! chaque valeur y est désignée par le nom de sa variable.
!
!   &treatments
!     strapping = 90.0, 120.0, 150.0
!     packing = 240.0, 300.0, 360.0
!     post_factor = 1.0, 1.0, ...
!   /
!
! Le programme relit ce fichier à chaque lancement : un changement vaut dès
! l'opération suivante. Le nom du fichier vient de la variable d'environnement
! FOLOSO_CONFIG ; à défaut, c'est data/traitements.nml. La halle doit avoir été lue avant :
! c'est elle qui dit combien il y a de postes.
!
! Durée d'un traitement = durée de base (traitement, taille) x coefficient du poste.
module config
  use kinds, only: dp
  use site, only: post_count, posts, clean
  use const, only: max_posts
  implicit none
  private
  public :: load_config, print_config, treatment_time

  ! "protected" : le reste du programme peut lire ces valeurs, mais seul ce module les change.
  ! Durée de base en secondes, par taille : petite, moyenne, grosse.
  real(dp), public, protected :: strapping(3) = 0.0_dp      ! cerclage
  real(dp), public, protected :: packing(3) = 0.0_dp        ! emballage
  ! Coefficient de chaque poste. 1 si le fichier n'en dit rien.
  ! Le tableau a la taille maximale ; seuls les "post_count" premiers servent, ceux de la halle lue.
  ! Un fichier écrit pour une halle qui avait plus de postes reste ainsi lisible.
  real(dp), public, protected :: post_factor(max_posts) = 1.0_dp

  ! Les incidents du pont, dans la rubrique "incidents" du même fichier. Sans elle : pas d'incident au hasard.
  ! "breakdown_percent" : la chance, en pour cent, qu'un mouvement du pont soit coupé par une panne électrique.
  ! "breakdown_min" et "breakdown_max" : la durée d'une panne est tirée au sort entre les deux, en secondes.
  ! Le tirage au sort est fait par le serveur ; le Fortran lit, contrôle et rend ces réglages.
  real(dp), public, protected :: breakdown_percent = 0.0_dp
  ! "drop_percent" : la chance, en pour cent, que le pont lâche la bobine qu'il porte pendant un mouvement.
  real(dp), public, protected :: drop_percent = 0.0_dp
  real(dp), public, protected :: breakdown_min = 120.0_dp, breakdown_max = 600.0_dp
  ! Après une collision, le pont est réparé au garage. La durée est tirée au sort entre un minimum et un maximum :
  ! en heures pour une collision légère ("light"), en jours pour une collision grave ("heavy").
  real(dp), public, protected :: light_repair_min = 2.0_dp, light_repair_max = 12.0_dp
  real(dp), public, protected :: heavy_repair_min = 2.0_dp, heavy_repair_max = 4.0_dp

contains

  ! Lit le fichier de réglages. "reason" est vide si tout va bien, sinon il dit ce qui cloche.
  subroutine load_config(reason)
    character(:), allocatable, intent(out) :: reason
    character(1024) :: file, message
    integer :: unit, status, length
    namelist /treatments/ strapping, packing, post_factor
    namelist /incidents/ breakdown_percent, breakdown_min, breakdown_max, drop_percent, &
                         light_repair_min, light_repair_max, heavy_repair_min, heavy_repair_max

    reason = ''
    call get_environment_variable('FOLOSO_CONFIG', file, length, status)
    if (status /= 0 .or. length == 0) file = 'data/traitements.nml'

    ! Une durée laissée à zéro après la lecture est une durée oubliée dans le fichier.
    strapping = 0.0_dp
    packing = 0.0_dp
    post_factor = 1.0_dp
    breakdown_percent = 0.0_dp
    drop_percent = 0.0_dp
    breakdown_min = 120.0_dp
    breakdown_max = 600.0_dp
    light_repair_min = 2.0_dp
    light_repair_max = 12.0_dp
    heavy_repair_min = 2.0_dp
    heavy_repair_max = 4.0_dp

    open (newunit=unit, file=trim(file), status='old', action='read', iostat=status)
    if (status /= 0) then
      reason = 'Fichier de reglages introuvable : '//clean(trim(file))
      return
    end if
    read (unit, nml=treatments, iostat=status, iomsg=message)
    if (status /= 0) then
      reason = 'Fichier de reglages illisible : '//clean(trim(message))
      close (unit)
      return
    end if
    ! La rubrique des incidents peut manquer : "is_iostat_end" dit qu'on a atteint la fin du fichier sans la trouver.
    rewind (unit)
    read (unit, nml=incidents, iostat=status, iomsg=message)
    close (unit)
    if (status /= 0 .and. .not. is_iostat_end(status)) then
      reason = 'Reglages, rubrique incidents illisible : '//clean(trim(message))
    else if (breakdown_percent < 0.0_dp .or. breakdown_percent > 100.0_dp) then
      reason = 'Incidents : la chance de panne va de 0 a 100 pour cent.'
    else if (drop_percent < 0.0_dp .or. drop_percent > 100.0_dp) then
      reason = 'Incidents : la chance de chute va de 0 a 100 pour cent.'
    else if (breakdown_min <= 0.0_dp .or. breakdown_max < breakdown_min) then
      reason = 'Incidents : il faut une duree de panne minimale positive, et une maximale au moins egale.'
    else if (light_repair_min <= 0.0_dp .or. light_repair_max < light_repair_min) then
      reason = 'Incidents : il faut une duree de reparation legere minimale positive, et une maximale au moins egale.'
    else if (heavy_repair_min <= 0.0_dp .or. heavy_repair_max < heavy_repair_min) then
      reason = 'Incidents : il faut une duree de reparation grave minimale positive, et une maximale au moins egale.'
    else if (any(strapping <= 0.0_dp)) then
      reason = 'Reglages : il faut trois durees de cerclage, toutes positives.'
    else if (any(packing <= 0.0_dp)) then
      reason = 'Reglages : il faut trois durees d''emballage, toutes positives.'
    else if (any(post_factor(:post_count) <= 0.0_dp)) then
      reason = 'Reglages : le coefficient d''un poste doit etre positif.'
    end if
  end subroutine load_config

  ! Durée du traitement d'une bobine de taille "size" sur le poste "post", en secondes.
  ! Un poste de vérification ne traite rien : 0.
  pure function treatment_time(post, size) result(seconds)
    integer, intent(in) :: post, size
    real(dp) :: seconds

    select case (posts(post)%kind)
    case ('strapping')
      seconds = strapping(size)*post_factor(post)
    case ('packing')
      seconds = packing(size)*post_factor(post)
    case default
      seconds = 0.0_dp
    end select
  end function treatment_time

  ! Les réglages en JSON, pour le serveur et la page de paramétrage.
  subroutine print_config()
    use json, only: num
    integer :: n

    print '(a)', '{"ok":true,'
    print '(a)', '"strapping":['//num(strapping(1))//','//num(strapping(2))//','//num(strapping(3))//'],'
    print '(a)', '"packing":['//num(packing(1))//','//num(packing(2))//','//num(packing(3))//'],'
    print '(a)', '"postFactor":['
    do n = 1, post_count
      print '(a)', num(post_factor(n))//merge(',', ' ', n < post_count)
    end do
    print '(a)', '],'
    print '(a)', '"breakdownPercent":'//num(breakdown_percent)//',"breakdownMin":'//num(breakdown_min) &
      //',"breakdownMax":'//num(breakdown_max)//',"dropPercent":'//num(drop_percent)//','
    print '(a)', '"lightRepairMin":'//num(light_repair_min)//',"lightRepairMax":'//num(light_repair_max) &
      //',"heavyRepairMin":'//num(heavy_repair_min)//',"heavyRepairMax":'//num(heavy_repair_max)//'}'
  end subroutine print_config

end module config
