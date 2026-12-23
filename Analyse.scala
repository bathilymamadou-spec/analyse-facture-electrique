// Partie C — Analyse.scala — Oulimata Badji
// Les 5 fonctions de la partie Analyse, écrites et expliquées le 23 décembre 2026.
// Aucun var, while, return ni .get.

// Aide interne de detecterConsommationsAnormales, pas une fonction
// publique du J1. Contrat : appelée seulement sur une liste non vide
// (groupBy ne produit jamais de groupe vide) ; nombre pair -> moyenne
// des deux éléments du milieu, en Double.
private def mediane(xs: List[Int]): Double =
  val triees = xs.sorted
  triees.length match
    case 0 => 0.0
    case n if n % 2 == 1 => triees(n / 2).toDouble
    case n => (triees(n / 2 - 1) + triees(n / 2)) / 2.0

def recapitulerAbonne(abonne: String, annee: Int, factures: List[Facture]): RecapAnnuel =
  val sesFactures = factures.filter(facture => facture.abonne == abonne && facture.annee == annee)
  val moisPresents = sesFactures.map(facture => facture.mois).toSet
  val moisManquants = (1 to 12).toList.filterNot(mois => moisPresents.contains(mois))
  val consommationTotale = sesFactures.map(facture => facture.consommation).sum
  val montantTotal = sesFactures.map(facture => facture.montantFcfa).sum
  RecapAnnuel(abonne, sesFactures.length, moisManquants, consommationTotale, montantTotal)

// Par abonné : un mois est anormal si sa consommation atteint au moins
// facteur × médiane des consommations de cet abonné. Médiane nulle ->
// aucune anomalie pour cet abonné (pas de division par zéro).
def detecterConsommationsAnormales(releves: List[Releve], facteur: Double): List[Anomalie] =
  val piles = releves.groupBy(_.abonne).toList.sortBy(_._1)
  piles.flatMap { case (abonne, relevesAbonne) =>
    val consommations = relevesAbonne.map(releve => releve.consommation)
    val m = mediane(consommations)
    if m <= 0 then Nil
    else
      val seuil = facteur * m
      val moisAnormaux = relevesAbonne.filter(releve => releve.consommation >= seuil).sortBy(releve => (releve.annee, releve.mois))
      moisAnormaux.map(releve =>
        Anomalie(abonne, releve.annee, releve.mois, TypeAnomalie.ConsommationElevee, releve.numeroLigne,
          f"${releve.consommation} kWh = ${releve.consommation / m}%.2f × la médiane $m".replace('.', ',')))
  }

// Pipeline, dans cet ordre : 1) ne garder que parametres.annee ;
// 2) detecterRemisesAZero sur les relevés bruts ; 3) retirerDoublons,
// les écartés deviennent des anomalies DoublonEcarte ; 4) facturer ;
// 5) detecterConsommationsAnormales sur les relevés gardés ;
// 6) un récapitulatif par abonné connu, dans l'ordre des paramètres.
def produireRapport(lecture: ResultatLecture, parametres: Parametres): Rapport =
  val relevesDeLAnnee = lecture.releves.filter(releve => releve.annee == parametres.annee)
  val anomaliesCompteur = detecterRemisesAZero(relevesDeLAnnee)
  val (relevesGardes, relevesEcartes) = retirerDoublons(relevesDeLAnnee)
  val anomaliesDoublon = relevesEcartes.map(releve =>
    Anomalie(releve.abonne, releve.annee, releve.mois, TypeAnomalie.DoublonEcarte,
      releve.numeroLigne, "même abonné, même mois : doublon écarté"))
  val factures = relevesGardes.map(releve => facturer(releve, parametres.bareme))
  val anomaliesElevees = detecterConsommationsAnormales(relevesGardes, parametres.facteurAnomalie)
  val recapitulatifs = parametres.abonnesConnus.map(abonne =>
    recapitulerAbonne(abonne, parametres.annee, factures))
  Rapport(factures, recapitulatifs,
    anomaliesCompteur ++ anomaliesDoublon ++ anomaliesElevees, lecture.rejets)

def formaterRapport(rapport: Rapport): List[String] =
  def anneeMois(annee: Int, mois: Int): String = f"$annee%d-$mois%02d"
  val lignesFactures = "Factures" :: rapport.factures.map(facture =>
    s"${facture.abonne} ${anneeMois(facture.annee, facture.mois)} : ${facture.consommation} kWh, ${facture.montantFcfa} FCFA")
  val lignesRecapitulatifs = "Récapitulatifs" :: rapport.recapitulatifs.map(recapitulatif =>
    val moisManquantsTexte =
      if recapitulatif.moisManquants.isEmpty then "aucun"
      else recapitulatif.moisManquants.mkString(", ")
    s"${recapitulatif.abonne} : ${recapitulatif.nbMois} mois, ${recapitulatif.consommationTotale} kWh, ${recapitulatif.montantTotalFcfa} FCFA, mois manquants : $moisManquantsTexte")
  val lignesAnomalies = "Anomalies" :: rapport.anomalies.map(anomalie =>
    s"${anomalie.abonne} ${anneeMois(anomalie.annee, anomalie.mois)} (ligne ${anomalie.numeroLigne}) : ${anomalie.genre.libelle} — ${anomalie.explication}")
  val lignesRejets = "Rejets" :: rapport.rejets.map(rejet =>
    s"Ligne ${rejet.numeroLigne} : ${rejet.motif.libelle} — ${rejet.contenu}")
  lignesFactures ++ lignesRecapitulatifs ++ lignesAnomalies ++ lignesRejets
