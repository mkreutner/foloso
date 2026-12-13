# Commandes du projet FoLoSo. Lancer "just" pour en voir la liste.

# Le compilateur et ses options. -J build range les fichiers .mod dans build/.
fc := "gfortran"
fflags := "-O2 -Wall -std=f2018 -J build"

# L'ordre compte : un module se compile avant ceux qui l'utilisent.
sources := "src/kinds.f90 src/const.f90 src/site.f90 src/partners.f90 src/hall.f90 src/heap.f90 src/astar.f90 src/json.f90 src/config.f90 src/stock.f90 src/planner.f90 src/main.f90"

# Affiche la liste des commandes
default:
    @{{ just_executable() }} --list

# Compile le programme pont
build:
    mkdir -p build
    {{ fc }} {{ fflags }} -o pont {{ sources }}

# Compile, puis lance le serveur sur http://localhost:4300
run: build
    node server.js

# Supprime ce que la compilation a produit
clean:
    rm -rf build pont
