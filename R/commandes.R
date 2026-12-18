# =============================================================================
# commandes.R — registre des commandes et suivi du budget
# =============================================================================
#
# Chaque commande passée à la Coopérative est décrite avec nouvelle_commande(),
# puis rangée dans REGISTRE, dans l'ordre d'envoi. Son numéro est sa position
# dans le registre. bilan_registre() vérifie les règles du sujet qui portent
# sur l'ensemble des commandes, et calcule le coût et le solde de chacune.
#
# Nécessite R/utils.R (tarifs et cout_commande()).


# --- Règles du sujet (sections 2 et 3) ---

NB_MAX_COMMANDES <- 4

# « Dernière commande au plus tard le mardi 5 janvier 2027 à midi. »
DATE_LIMITE <- as.POSIXct("2027-01-05 12:00", tz = "Europe/Paris")

MISSIONS <- c("M1", "M2", "M3", "M4", "M5")

# Noms des engrais tels qu'ils figurent dans le modèle de courriel du sujet.
ENGRAIS <- c("aucun", "organique", "mineral")

# ANOVA et Tukey (M4) comparent la variabilité entre engrais à la variabilité
# à l'intérieur de chaque engrais. Celle-ci ne s'estime qu'avec au moins
# 2 arbres par engrais.
NB_MIN_ARBRES_PAR_ENGRAIS <- 2


# --- Vérifier qu'une commande sert les missions annoncées ---
#
# Chaque mission a besoin d'une donnée précise, imposée par l'outil choisi
# (rapport/rapport.qmd) :
#   M1 (Student) et M3 (Welch) : le sucre, donc le laboratoire
#   M2 (test de proportion)    : la tavelure, donc l'inspection
#   M4 (ANOVA + Tukey)         : un engrais attribué au hasard, donc une expérience
#   M5 (régression linéaire)   : le rendement (mesuré, ou inclus dans l'expérience)

verifier_missions <- function(type, mesures, missions) {

  if (length(missions) == 0) {
    stop("une commande doit indiquer au moins une mission")
  }

  for (mission in missions) {
    if (!(mission %in% MISSIONS)) {
      stop("mission inconnue : ", mission, ". Missions possibles : ",
           paste(MISSIONS, collapse = ", "))
    }
  }

  apporte_sucre     <- "laboratoire" %in% mesures
  apporte_tavelure  <- "inspection" %in% mesures
  apporte_rendement <- "rendement" %in% mesures || type == "experience"

  if ("M1" %in% missions && !apporte_sucre) {
    stop("M1 porte sur le sucre : la commande doit comprendre le laboratoire")
  }

  if ("M2" %in% missions && !apporte_tavelure) {
    stop("M2 porte sur la tavelure : la commande doit comprendre l'inspection")
  }

  if ("M3" %in% missions && !apporte_sucre) {
    stop("M3 porte sur le sucre : la commande doit comprendre le laboratoire")
  }

  if ("M4" %in% missions && type != "experience") {
    stop("M4 demande l'effet de l'engrais lui-même : seule une expérience, ",
         "où l'engrais est attribué au hasard, y répond")
  }

  if ("M5" %in% missions && !apporte_rendement) {
    stop("M5 porte sur le rendement : la commande doit comprendre le rendement")
  }
}


# --- Vérifier les effectifs par engrais d'une expérience ---
#
# Exemple valide : c(aucun = 30, organique = 30, mineral = 30) pour 90 arbres.

verifier_effectifs <- function(effectifs, n_arbres) {

  if (length(effectifs) != length(ENGRAIS) || !setequal(names(effectifs), ENGRAIS)) {
    stop("les effectifs doivent donner un nombre d'arbres pour chacun des engrais : ",
         paste(ENGRAIS, collapse = ", "))
  }

  for (engrais in ENGRAIS) {
    effectif <- effectifs[[engrais]]

    effectif_valide <- is.numeric(effectif) &&
                       !is.na(effectif) &&
                       effectif == round(effectif) &&
                       effectif >= NB_MIN_ARBRES_PAR_ENGRAIS

    if (!effectif_valide) {
      stop("engrais « ", engrais, " » : il faut un nombre entier d'au moins ",
           NB_MIN_ARBRES_PAR_ENGRAIS, " arbres pour l'ANOVA et Tukey (M4)")
    }
  }

  if (sum(effectifs) != n_arbres) {
    stop("les effectifs totalisent ", sum(effectifs), " arbres, ",
         "mais la commande en annonce ", n_arbres)
  }
}


# --- Décrire une commande ---
#
# Les champs reprennent le modèle de courriel du sujet :
#   type          : "observation", "complement" ou "experience"
#   n_arbres      : nombre d'arbres
#   mesures       : par exemple c("laboratoire", "inspection")
#   ciblage       : "aucun", ou la condition écrite comme dans le courriel
#                   (par exemple "variete = Metz")
#   effectifs     : expérience uniquement, par exemple
#                   c(aucun = 30, organique = 30, mineral = 30)
#   missions      : par exemple c("M1", "M2", "M3")
#   justification : 2 ou 3 lignes (quelle mission, pourquoi cet effectif)
#   date_envoi    : "AAAA-MM-JJ HH:MM", ou NA tant qu'elle n'est pas envoyée
#
# Renvoie une liste qui contient aussi le coût calculé par cout_commande().

nouvelle_commande <- function(type, n_arbres, mesures = c(), ciblage = "aucun",
                              effectifs = c(), missions = c(), justification = "",
                              date_envoi = NA) {

  # 1. Ciblage ----------------------------------------------------------------

  if (!is.character(ciblage) || length(ciblage) != 1 || is.na(ciblage) ||
      trimws(ciblage) == "") {
    stop("ciblage doit valoir \"aucun\" ou décrire la condition, ",
         "par exemple \"variete = Metz\"")
  }

  avec_ciblage <- ciblage != "aucun"


  # 2. Coût (vérifie aussi le type, le nombre d'arbres et les mesures) --------

  cout <- cout_commande(type, n_arbres, mesures, avec_ciblage)


  # 3. Effectifs par engrais --------------------------------------------------

  if (type == "experience") {
    verifier_effectifs(effectifs, n_arbres)
  } else if (length(effectifs) > 0) {
    stop("les effectifs par engrais ne concernent que les expériences")
  }


  # 4. Missions et justification ----------------------------------------------

  verifier_missions(type, mesures, missions)

  if (!is.character(justification) || length(justification) != 1 ||
      is.na(justification) || trimws(justification) == "") {
    stop("une commande doit être justifiée (quelle mission, pourquoi cet effectif)")
  }


  # 5. Date d'envoi -----------------------------------------------------------

  if (length(date_envoi) != 1) {
    stop("date_envoi doit être une seule date, au format \"AAAA-MM-JJ HH:MM\"")
  }

  if (!is.na(date_envoi)) {
    date_lue <- as.POSIXct(date_envoi, tz = "Europe/Paris", format = "%Y-%m-%d %H:%M")

    if (is.na(date_lue)) {
      stop("date d'envoi illisible : ", date_envoi,
           ". Format attendu : \"AAAA-MM-JJ HH:MM\"")
    }

    date_envoi <- date_lue
  }


  commande <- list(
    type          = type,
    n_arbres      = n_arbres,
    mesures       = mesures,
    ciblage       = ciblage,
    effectifs     = effectifs,
    missions      = missions,
    justification = justification,
    date_envoi    = date_envoi,
    cout          = cout
  )

  return(commande)
}


# --- Bilan du registre ---
#
# Vérifie les règles qui portent sur l'ensemble des commandes :
#   - au plus 4 commandes ;
#   - chaque commande coûte au plus le solde restant (sinon la Coopérative
#     la refuse) ;
#   - les commandes envoyées le sont dans l'ordre du registre, et au plus
#     tard à la date limite.
# Renvoie un tableau d'une ligne par commande, avec le coût et le solde.

bilan_registre <- function(registre) {

  if (length(registre) > NB_MAX_COMMANDES) {
    stop("le registre contient ", length(registre), " commandes : ",
         "le sujet en autorise au plus ", NB_MAX_COMMANDES)
  }

  bilan <- data.frame()
  solde <- BUDGET_INITIAL
  date_precedente <- NA

  for (numero in seq_along(registre)) {
    commande <- registre[[numero]]

    # Budget
    if (commande$cout > solde) {
      stop("commande n°", numero, " : elle coûte ", commande$cout, " DL, ",
           "mais il ne reste que ", solde, " DL. La Coopérative la refuserait")
    }

    # Dates
    if (!is.na(commande$date_envoi)) {

      if (commande$date_envoi > DATE_LIMITE) {
        stop("commande n°", numero, " : envoyée après la date limite ",
             "(mardi 5 janvier 2027 à midi)")
      }

      if (!is.na(date_precedente) && commande$date_envoi < date_precedente) {
        stop("commande n°", numero, " : envoyée avant la commande précédente. ",
             "Le registre doit suivre l'ordre d'envoi")
      }

      date_precedente <- commande$date_envoi
    }

    # Ligne du bilan
    if (length(commande$mesures) == 0) {
      mesures_lisibles <- "aucune"
    } else {
      mesures_lisibles <- paste(commande$mesures, collapse = ", ")
    }

    ligne <- data.frame(
      numero      = numero,
      type        = commande$type,
      n_arbres    = commande$n_arbres,
      mesures     = mesures_lisibles,
      ciblage     = commande$ciblage,
      missions    = paste(commande$missions, collapse = ", "),
      cout        = commande$cout,
      solde_avant = solde,
      solde_apres = solde - commande$cout
    )

    bilan <- rbind(bilan, ligne)
    solde <- solde - commande$cout
  }

  return(bilan)
}


# --- Solde restant ---

solde_restant <- function(registre) {

  solde <- BUDGET_INITIAL

  for (commande in registre) {
    solde <- solde - commande$cout
  }

  return(solde)
}


# --- Registre du groupe ---
# Ajouter ici chaque commande, dans l'ordre d'envoi, au moment où on l'envoie.

REGISTRE <- list()
