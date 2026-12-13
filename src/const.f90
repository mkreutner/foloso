! Ce qui ne change jamais, quelle que soit la halle : les formes des objets (les types),
! les codes d'état d'une bobine, et la taille des tableaux qui servent à lire la configuration.
!
! Tout le reste - dimensions, vitesses, zones, postes, portes - est un réglage :
! il est lu dans un fichier par le module "site".
module const
  use kinds, only: dp
  implicit none
  public

  ! --- Les formes des objets de la halle --------------------------------------
  ! Un type dérivé est un groupe de valeurs qui vont ensemble.

  ! Une zone de rangement : des berceaux alignés en rangées, pour des bobines couchées.
  type :: zone_t
    character(24) :: name = '' ! nom affiché : G1, P2...
    integer  :: size = 0       ! taille de bobine prévue : 1 petite, 2 moyenne, 3 grosse
    real(dp) :: x = 0.0_dp     ! début de la zone le long de X, en mètres
    real(dp) :: y = 0.0_dp     ! centre de la première rangée le long de Y, en mètres
    integer  :: rows = 0       ! nombre de rangées
    integer  :: columns = 0    ! berceaux par rangée
  end type zone_t

  ! Une autre zone rectangulaire : son rôle, son nom affiché, et deux coins opposés en mètres.
  ! Rôles : strapping (cerclage), packing (emballage), check (vérification), scrap (rebuts), truck (camion).
  type :: area_t
    character(12) :: kind = ''
    character(24) :: name = ''
    real(dp) :: x1 = 0.0_dp, y1 = 0.0_dp, x2 = 0.0_dp, y2 = 0.0_dp
  end type area_t

  ! Un poste : une bobine s'y pose au sol, rien ne s'empile dessus.
  !   strapping  la bobine y est cerclée ;
  !   packing    la bobine y est emballée ;
  !   check      la bobine ne change pas, un humain vient la contrôler ;
  !   scrap      seules les bobines au rebut y sont admises, en attendant de quitter la halle.
  type :: post_t
    character(12) :: kind = ''
    real(dp) :: x = 0.0_dp, y = 0.0_dp   ! centre du poste, en mètres
  end type post_t

  ! Une porte : son rôle, son nom, son centre sur le mur et sa largeur, en mètres.
  ! Rôles : track (voie ferrée), truck (camion), people (piétons).
  type :: door_t
    character(12) :: kind = ''
    character(24) :: name = ''
    real(dp) :: x = 0.0_dp, y = 0.0_dp, width = 0.0_dp
  end type door_t

  ! Un partenaire : quelqu'un d'extérieur à la halle, d'où viennent ou vers qui partent les bobines.
  ! Rôles : supplier (fournisseur), client, site (un autre site du groupe), steelworks (aciérie, pour les rebuts).
  ! "train" et "truck" disent par où il se sert : .true. ou .false.
  type :: partner_t
    character(12) :: kind = ''
    character(24) :: name = ''
    logical :: train = .false.
    logical :: truck = .false.
  end type partner_t

  ! --- Les codes --------------------------------------------------------------
  ! L'état d'une bobine. L'ordre est imposé : brute, puis cerclée, puis emballée.
  integer, parameter :: status_raw = 0, status_strapped = 1, status_packed = 2

  ! Le sort d'une bobine après une anomalie de traitement.
  !   flag_blocked : en attente de la décision d'un humain. Le pont ne la prend pas.
  !   flag_scrap   : au rebut. Elle n'est plus traitée et ne part pas sur le train.
  integer, parameter :: flag_none = 0, flag_blocked = 1, flag_scrap = 2

  ! --- Les limites de lecture ---------------------------------------------------
  ! Le fichier de configuration est lu dans des tableaux de cette taille, puis recopié
  ! dans des tableaux à la bonne mesure. Ce sont des plafonds, pas des réglages.
  integer, parameter :: max_zones = 50, max_areas = 50, max_posts = 200, max_doors = 50, max_partners = 50
  ! Nombre de zones fermées (un humain y travaille) qu'on sait lire en même temps.
  integer, parameter :: max_closed = 10

end module const
