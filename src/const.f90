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

  ! --- Les emplacements -----------------------------------------------------
  integer, parameter  :: rows = 5, columns = 12
  integer, parameter  :: slot_count = rows*columns
  ! Nombre de bobines au plus sur un emplacement.
  integer, parameter  :: levels = 3
  ! Centre du premier emplacement et pas entre deux emplacements, en mètres.
  real(dp), parameter :: slot_first_x = 8.0_dp, slot_pitch_x = 9.5_dp
  real(dp), parameter :: slot_first_y = 4.0_dp, slot_pitch_y = 6.0_dp
  ! Choix d'un emplacement au déchargement : secondes ajoutées par bobine déjà empilée.
  real(dp), parameter :: stack_penalty = 8.0_dp

  ! --- Le train -------------------------------------------------------------
  integer, parameter  :: wagon_count = 10
  ! Centre du premier wagon, pas entre deux wagons, position de la voie, en mètres.
  real(dp), parameter :: wagon_first_x = 24.0_dp, wagon_pitch_x = 8.0_dp, track_y = 36.0_dp
  ! Plancher, longueur et largeur d'un wagon, en mètres.
  real(dp), parameter :: wagon_height = 1.0_dp, wagon_length = 6.0_dp, wagon_width = 3.0_dp

  ! --- Les bobines ----------------------------------------------------------
  ! Emprise au sol, la même pour toutes, en mètres.
  real(dp), parameter :: coil_size = 2.0_dp
  ! Hauteur et diamètre par taille : petite, moyenne, grosse.
  real(dp), parameter :: coil_heights(3) = [1.0_dp, 1.5_dp, 2.0_dp]
  real(dp), parameter :: coil_diameters(3) = [1.4_dp, 2.0_dp, 2.6_dp]

end module const
