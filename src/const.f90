! Toutes les constantes du modèle, à un seul endroit.
! Changer une valeur ici, recompiler : tout le programme suit.
! Les valeurs sont inventées, elles ne viennent d'aucun site réel.
module const
  use kinds, only: dp
  implicit none
  public

  ! --- La halle -------------------------------------------------------------
  ! Longueur (X), largeur (Y) et hauteur sous crochet (Z), en mètres.
  real(dp), parameter :: hall_length = 120.0_dp, hall_width = 40.0_dp, hall_top = 12.0_dp
  ! Côté d'une case de la grille, en mètres.
  real(dp), parameter :: cell_step = 0.5_dp

  ! --- Le pont --------------------------------------------------------------
  ! Vitesses du pont (X), du chariot (Y) et du levage (Z), en m/s.
  real(dp), parameter :: crane_speed(3) = [1.5_dp, 1.0_dp, 0.3_dp]
  ! Garde au-dessus d'un obstacle, à vide, en mètres.
  ! En charge, elle grandit de la hauteur de la bobine portée.
  real(dp), parameter :: empty_margin = 0.5_dp
  ! Le garage du pont : là où il se range, crochet en haut, sans survoler aucune zone.
  ! En bas à droite, entre la place de camion C03 et la voie, à l'opposé de la porte des piétons.
  real(dp), parameter :: crane_parking(2) = [118.0_dp, 29.0_dp]
  ! Position du pont quand aucun état ne la donne, x et y en mètres.
  real(dp), parameter :: crane_home(2) = [4.0_dp, 4.0_dp]

  ! --- Le coût d'un changement de direction, en secondes ----------------------
  ! Un changement horizontal (pont ou chariot) lance du ballant : il coûte cher,
  ! et plus cher avec une bobine lourde. Un changement du levage coûte peu.
  real(dp), parameter :: turn_horizontal_empty = 2.0_dp
  real(dp), parameter :: turn_horizontal_loaded(3) = [4.0_dp, 6.0_dp, 8.0_dp]   ! petite, moyenne, grosse
  real(dp), parameter :: turn_vertical = 0.5_dp

  ! --- Les zones de rangement -----------------------------------------------
  ! Les bobines sont couchées sur l'arrondi, dans des berceaux alignés en rangées.
  ! Chaque zone est prévue pour une taille de bobine : 1 petite, 2 moyenne, 3 grosse.
  ! Une zone est décrite par un type dérivé : un groupe de valeurs qui vont ensemble.
  type :: zone_t
    character(2) :: name      ! nom affiché : G1, P2...
    integer  :: size          ! taille prévue
    real(dp) :: x             ! début de la zone le long de X, en mètres
    real(dp) :: y             ! centre de la première rangée le long de Y, en mètres
    integer  :: rows          ! nombre de rangées
    integer  :: columns       ! berceaux par rangée
  end type zone_t

  ! Bande du haut : deux zones de grosses, puis des petites au-dessus des moyennes.
  ! Bande du bas, au-dessus de la voie : petites, moyennes, grosses.
  ! Entre les deux bandes, une allée reste libre : le pont a toujours un passage.
  type(zone_t), parameter :: zones(*) = [ &
    zone_t('G1', 3,  3.0_dp,  3.5_dp, 5,  8), &
    zone_t('G2', 3, 29.0_dp,  3.5_dp, 5,  8), &
    zone_t('P1', 1, 55.0_dp,  3.5_dp, 2, 13), &
    zone_t('M1', 2, 55.0_dp, 12.5_dp, 2, 10), &
    zone_t('P2', 1,  3.0_dp, 22.5_dp, 3, 13), &
    zone_t('M2', 2, 29.0_dp, 22.5_dp, 3, 10), &
    zone_t('G3', 3, 55.0_dp, 22.5_dp, 3,  8)]
  integer, parameter  :: zone_count = size(zones)
  ! Pas entre deux rangées d'une zone le long de Y, en mètres.
  real(dp), parameter :: row_pitch = 3.0_dp
  ! Jeu entre deux bobines voisines de la taille de la zone, en mètres.
  real(dp), parameter :: cradle_gap = 0.2_dp
  ! Un berceau est une place au SOL. Un creux est une place au SOL+1, entre deux berceaux voisins.
  integer, parameter  :: cradle_count = sum(zones%rows*zones%columns)
  integer, parameter  :: saddle_count = sum(zones%rows*(zones%columns - 1))

  ! --- Les autres zones et les portes ----------------------------------------
  ! Les camions et les portes sont seulement décrits et dessinés pour l'instant.
  ! Une zone rectangulaire : son rôle, son nom affiché, et deux coins opposés en mètres.
  type :: area_t
    character(12) :: kind     ! strapping (cerclage), packing (emballage), check (vérification),
                              ! scrap (rebuts), truck (camion)
    character(12) :: name
    real(dp) :: x1, y1, x2, y2
  end type area_t

  type(area_t), parameter :: areas(*) = [ &
    area_t('strapping', 'Cerclage',     81.0_dp,  2.0_dp,  93.0_dp,  9.0_dp), &
    area_t('packing',   'Emballage',    81.0_dp, 11.0_dp,  93.0_dp, 19.0_dp), &
    area_t('check',     'Verification', 97.0_dp,  2.0_dp, 117.0_dp,  9.0_dp), &
    area_t('scrap',     'Rebuts',       81.0_dp, 21.0_dp,  93.0_dp, 30.0_dp), &
    area_t('truck',     'C01',          97.0_dp, 11.0_dp, 117.0_dp, 14.5_dp), &
    area_t('truck',     'C02',          97.0_dp, 16.0_dp, 117.0_dp, 19.5_dp), &
    area_t('truck',     'C03',          97.0_dp, 21.0_dp, 117.0_dp, 24.5_dp)]

  ! Les postes de traitement : une bobine s'y pose au sol, rien ne s'empile dessus.
  ! Poser une bobine sur un poste de cerclage la cercle ; sur un poste d'emballage, l'emballe.
  ! Un poste de vérification ne change rien à la bobine : c'est un humain qui vient la contrôler.
  ! Un poste de la zone des rebuts ne reçoit que des bobines au rebut, de toute taille : elles y
  ! attendent de quitter la halle. Les nouveaux postes s'ajoutent toujours à la fin de la liste,
  ! pour qu'un état gardé reste lisible.
  type :: post_t
    character(12) :: kind     ! strapping (cerclage), packing (emballage), check (vérification) ou scrap (rebuts)
    real(dp) :: x, y          ! centre du poste, en mètres
  end type post_t

  type(post_t), parameter :: posts(*) = [ &
    post_t('strapping', 83.5_dp,  3.5_dp), post_t('strapping', 87.0_dp,  3.5_dp), post_t('strapping', 90.5_dp,  3.5_dp), &
    post_t('strapping', 83.5_dp,  6.5_dp), post_t('strapping', 87.0_dp,  6.5_dp), post_t('strapping', 90.5_dp,  6.5_dp), &
    post_t('packing',   83.5_dp, 12.5_dp), post_t('packing',   87.0_dp, 12.5_dp), post_t('packing',   90.5_dp, 12.5_dp), &
    post_t('packing',   83.5_dp, 15.5_dp), post_t('packing',   87.0_dp, 15.5_dp), post_t('packing',   90.5_dp, 15.5_dp), &
    post_t('check',    102.0_dp,  3.5_dp), post_t('check',    112.0_dp,  3.5_dp), &
    post_t('check',    102.0_dp,  6.5_dp), post_t('check',    112.0_dp,  6.5_dp), &
    post_t('scrap',     83.5_dp, 22.5_dp), post_t('scrap',     87.0_dp, 22.5_dp), post_t('scrap',     90.5_dp, 22.5_dp), &
    post_t('scrap',     83.5_dp, 25.5_dp), post_t('scrap',     87.0_dp, 25.5_dp), post_t('scrap',     90.5_dp, 25.5_dp), &
    post_t('scrap',     83.5_dp, 28.5_dp), post_t('scrap',     87.0_dp, 28.5_dp), post_t('scrap',     90.5_dp, 28.5_dp)]
  integer, parameter :: post_count = size(posts)

  ! L'état d'une bobine. L'ordre est imposé : brute, puis cerclée, puis emballée.
  integer, parameter :: status_raw = 0, status_strapped = 1, status_packed = 2

  ! Le sort d'une bobine après une anomalie de traitement.
  !   flag_blocked : en attente de la décision d'un humain. Le pont ne la prend pas.
  !   flag_scrap   : au rebut. Elle n'est plus traitée et ne part pas sur le train.
  integer, parameter :: flag_none = 0, flag_blocked = 1, flag_scrap = 2

  ! Une porte : son nom, son centre sur le mur (x vaut 0 ou la longueur de la halle) et sa largeur.
  type :: door_t
    character(12) :: name
    real(dp) :: x, y, width
  end type door_t

  type(door_t), parameter :: doors(*) = [ &
    door_t('Voie ouest',   0.0_dp, 36.0_dp,  5.0_dp), &
    door_t('Voie est',   120.0_dp, 36.0_dp,  5.0_dp), &
    door_t('C01',        120.0_dp, 12.75_dp, 3.5_dp), &
    door_t('C02',        120.0_dp, 17.75_dp, 3.5_dp), &
    door_t('C03',        120.0_dp, 22.75_dp, 3.5_dp), &
    door_t('Pietons',      0.0_dp, 19.5_dp,  1.5_dp)]

  ! --- Les zones fermées ----------------------------------------------------
  ! Quand un humain travaille dans une zone, elle est fermée : le pont ne la survole pas,
  ! à aucune hauteur, et rien ne s'y prend ni ne s'y pose. Le serveur dit lesquelles.
  ! Nombre de zones fermées qu'on sait lire en même temps.
  integer, parameter :: max_closed = 10

  ! --- Le train -------------------------------------------------------------
  integer, parameter  :: wagon_count = 10
  ! Centre du premier wagon, pas entre deux wagons, position de la voie, en mètres.
  real(dp), parameter :: wagon_first_x = 24.0_dp, wagon_pitch_x = 8.0_dp, track_y = 36.0_dp
  ! Plancher, longueur et largeur d'un wagon, en mètres.
  real(dp), parameter :: wagon_height = 1.0_dp, wagon_length = 6.0_dp, wagon_width = 3.0_dp

  ! --- Les bobines ----------------------------------------------------------
  ! Largeur (le long de l'axe de la bobine), la même pour toutes, en mètres.
  real(dp), parameter :: coil_width = 2.0_dp
  ! Diamètre par taille : petite, moyenne, grosse. Couchée, c'est aussi la hauteur de la bobine.
  real(dp), parameter :: coil_diameters(3) = [1.4_dp, 2.0_dp, 2.6_dp]

end module const
