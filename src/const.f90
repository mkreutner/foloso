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
  integer, parameter  :: zone_count = 3
  integer, parameter  :: zone_size(zone_count) = [3, 2, 1]
  ! Début de chaque zone le long de X, en mètres.
  real(dp), parameter :: zone_start(zone_count) = [6.0_dp, 38.0_dp, 64.0_dp]
  ! Rangées par zone, et berceaux par rangée.
  integer, parameter  :: rows = 5, columns = 10
  ! Centre de la première rangée et pas entre deux rangées le long de Y, en mètres.
  real(dp), parameter :: row_first_y = 4.0_dp, row_pitch_y = 6.0_dp
  ! Jeu entre deux bobines voisines de la taille de la zone, en mètres.
  real(dp), parameter :: cradle_gap = 0.2_dp
  ! Un berceau est une place au SOL. Un creux est une place au SOL+1, entre deux berceaux voisins.
  integer, parameter  :: cradle_count = zone_count*rows*columns
  integer, parameter  :: saddle_count = zone_count*rows*(columns - 1)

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
