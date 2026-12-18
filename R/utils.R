# =============================================================================
# utils.R — constantes et fonctions communes
# =============================================================================

# --- Identité du groupe ---
MEMBRE_1   <- list(nom = "Lesueur", prenom = "Romain", num = "32622155") 
MEMBRE_2   <- list(nom = "Ouder", prenom = "Nathan", num = "32310008")   
# Identifiant imposé par le sujet : les deux numéros d'étudiant par ordre
# croissant, séparés par un tiret. Il détermine le registre de la Coopérative.
NUMS_ETUDIANTS <- c(MEMBRE_1$num, MEMBRE_2$num)
ID_GROUPE  <- paste(NUMS_ETUDIANTS[order(as.numeric(NUMS_ETUDIANTS))], collapse = "-")

# --- Catalogue de la Coopérative (sujet, section 3) ---
# Seuls les prix écrits dans le sujet sont codés : une commande dont le prix
# n'y est pas fixé est refusée plutôt que chiffrée sur une hypothèse.
BUDGET_INITIAL  <- 1400                 # DL
FRAIS_DOSSIER   <- 20                   # DL par commande
PRIX_FICHE      <- 1                    # DL par arbre neuf
PRIX_CIBLAGE    <- 2                    # DL par arbre
PRIX_EXPERIENCE <- 7                    # DL par arbre, fiche et rendement inclus
PRIX_MESURES    <- c(rendement = 3, laboratoire = 4, inspection = 1)  # DL par arbre
TYPES_COMMANDE  <- c("observation", "complement", "experience")

# --- Coût d'une commande ---
# Prix par arbre selon le type de commande :
#   observation : fiche + mesures (+ ciblage)
#   complement  : mesures seules, sur des arbres déjà achetés
#   experience  : prix forfaitaire (fiche et rendement de la saison suivante)
# Coût total = frais de dossier + nombre d'arbres x prix par arbre.
cout_commande <- function(type, n_arbres, mesures = character(0), ciblage = FALSE) {
  if (!is.character(type) || length(type) != 1 || !type %in% TYPES_COMMANDE) {
    stop("type must be one of: ", paste(TYPES_COMMANDE, collapse = ", "))
  }

  if (!is.numeric(n_arbres) || length(n_arbres) != 1 || is.na(n_arbres) ||
      n_arbres < 1 || n_arbres != round(n_arbres)) {
    stop("n_arbres must be a single positive whole number")
  }
  if (!is.character(mesures)) {
    stop("mesures must be a character vector")
  }
  inconnues <- setdiff(mesures, names(PRIX_MESURES))
  if (length(inconnues) > 0) {
    stop("unknown measure(s): ", paste(inconnues, collapse = ", "),
         "; expected: ", paste(names(PRIX_MESURES), collapse = ", "))
  }
  if (anyDuplicated(mesures)) {
    stop("each measure must be listed only once")
  }
  if (!is.logical(ciblage) || length(ciblage) != 1 || is.na(ciblage)) {
    stop("ciblage must be TRUE or FALSE")
  }

  prix_mesures <- sum(PRIX_MESURES[mesures])

  prix_par_arbre <- switch(type,
    observation = {
      PRIX_FICHE + prix_mesures + if (ciblage) PRIX_CIBLAGE else 0
    },
    complement = {
      # Le sujet fixe le prix du complément aux « mesures seules ».
      if (length(mesures) == 0) {
        stop("a complement order must include at least one measure")
      }
      if (ciblage) {
        stop("a complement order targets trees by identifier, not by ciblage")
      }
      prix_mesures
    },
    experience = {
      # Le rendement est inclus dans le forfait ; les autres mesures se
      # commandent ensuite par complément.
      if (length(mesures) > 0) {
        stop("an experiment order takes no measure: yield is included, ",
             "other measures require a complement order")
      }
      # Le sujet autorise le ciblage dans une expérience sans en fixer le prix.
      if (ciblage) {
        stop("the subject does not state the price of ciblage in an experiment")
      }
      PRIX_EXPERIENCE
    }
  )

  FRAIS_DOSSIER + n_arbres * prix_par_arbre
}

