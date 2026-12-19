# =============================================================================
# utils.R — constantes et fonctions communes
# =============================================================================


# --- Identité du groupe ---

MEMBRE_1 <- list(nom = "Lesueur", prenom = "Romain", num = "32622155")
MEMBRE_2 <- list(nom = "Ouder",   prenom = "Nathan", num = "32310008")

# Identifiant imposé par le sujet : les deux numéros d'étudiant par ordre
# croissant, séparés par un tiret. C'est lui qui détermine notre registre.
# Les numéros restent du texte pour ne jamais perdre un zéro en tête ;
# on les compare comme des nombres pour les trier.
if (as.numeric(MEMBRE_1$num) < as.numeric(MEMBRE_2$num)) {
  ID_GROUPE <- paste(MEMBRE_1$num, MEMBRE_2$num, sep = "-")
} else {
  ID_GROUPE <- paste(MEMBRE_2$num, MEMBRE_1$num, sep = "-")
}


# --- Catalogue de la Coopérative (sujet, section 3) ---
# Seuls les prix écrits dans le sujet sont codés. Une commande dont le prix
# n'y est pas fixé est refusée, plutôt que chiffrée sur une hypothèse.

BUDGET_INITIAL  <- 1400   # DL
FRAIS_DOSSIER   <- 20     # DL par commande
PRIX_FICHE      <- 1      # DL par arbre neuf
PRIX_CIBLAGE    <- 2      # DL par arbre
PRIX_EXPERIENCE <- 7      # DL par arbre, fiche et rendement inclus

# Vecteur nommé : PRIX_MESURES["laboratoire"] vaut 4.
PRIX_MESURES <- c(rendement = 3, laboratoire = 4, inspection = 1)   # DL par arbre

TYPES_COMMANDE <- c("observation", "complement", "experience")


# --- Coût d'une commande ---
#
# Prix d'un arbre selon le type de commande :
#   observation : fiche + mesures (+ ciblage)
#   complement  : mesures seules, sur des arbres déjà achetés
#   experience  : forfait (fiche et rendement de la saison suivante) (+ ciblage)
#
# Coût total = frais de dossier + nombre d'arbres x prix d'un arbre
#
# Exemple : cout_commande("observation", 60, c("laboratoire", "inspection"))
#           renvoie 20 + 60 x (1 + 4 + 1) = 380

cout_commande <- function(type, n_arbres, mesures = c(), ciblage = FALSE) {

  # 1. Vérifier les arguments -------------------------------------------------

  if (length(type) != 1 || !(type %in% TYPES_COMMANDE)) {
    stop("type de commande inconnu. Types possibles : ",
         paste(TYPES_COMMANDE, collapse = ", "))
  }

  n_arbres_valide <- is.numeric(n_arbres) &&
                     length(n_arbres) == 1 &&
                     !is.na(n_arbres) &&
                     n_arbres >= 1 &&
                     n_arbres == round(n_arbres)

  if (!n_arbres_valide) {
    stop("n_arbres doit être un nombre entier supérieur ou égal à 1")
  }

  for (mesure in mesures) {
    if (!(mesure %in% names(PRIX_MESURES))) {
      stop("mesure inconnue : ", mesure, ". Mesures possibles : ",
           paste(names(PRIX_MESURES), collapse = ", "))
    }
  }

  if (any(duplicated(mesures))) {
    stop("chaque mesure ne doit apparaître qu'une seule fois")
  }

  if (!isTRUE(ciblage) && !isFALSE(ciblage)) {
    stop("ciblage doit valoir TRUE ou FALSE")
  }


  # 2. Calculer le prix d'un arbre --------------------------------------------

  # Somme des prix des mesures demandées (0 si aucune mesure).
  prix_des_mesures <- sum(PRIX_MESURES[mesures])

  prix_par_arbre <- switch(type,

    observation = {
      prix <- PRIX_FICHE + prix_des_mesures

      if (ciblage) {
        prix <- prix + PRIX_CIBLAGE
      }

      prix
    },

    complement = {
      # Le sujet fixe le prix du complément aux « mesures seules ».
      if (length(mesures) == 0) {
        stop("un complément doit comporter au moins une mesure")
      }
      if (ciblage) {
        stop("un complément désigne les arbres par leur identifiant, ", "pas par un ciblage")
      }

      prix_des_mesures
    },

    experience = {
      # Le rendement est compris dans le forfait. Les autres mesures se
      # commandent ensuite par un complément.
      if (length(mesures) > 0) {
        stop("une expérience ne prend aucune mesure : le rendement est inclus, ",
             "les autres mesures passent par un complément")
      }

      prix <- PRIX_EXPERIENCE

      # Catalogue : « ciblage possible » dans une expérience, et le ciblage
      # coûte « + 2 DL / arbre » sans exception.
      if (ciblage) {
        prix <- prix + PRIX_CIBLAGE
      }

      prix
    }
  )


  # 3. Calculer le coût total -------------------------------------------------

  cout_total <- FRAIS_DOSSIER + n_arbres * prix_par_arbre

  return(cout_total)
}
