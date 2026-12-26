// Détermination de la médiane de la consommation par client
private def mediane(xs: List[Int]): Double =
  val triees = xs.sorted
  triees.length match
    case 0 => 0.0
    case n if n % 2 == 1 => triees(n / 2).toDouble
    case n => (triees(n / 2 - 1).toDouble + triees(n / 2)) / 2.0

// Résumé de l'année d'une personne
def recapitulerAbonne(abonne: String, annee: Int, factures: List[Facture]): RecapAnnuel =
  val sesFactures = factures.filter(facture => facture.abonne == abonne && facture.annee == annee)
  val moisPresents = sesFactures.map(facture => facture.mois).toSet
  val moisManquants = (1 to 12).toList.filterNot(mois => moisPresents.contains(mois))
  val consommationTotale = sesFactures.map(facture => facture.consommation).sum
  val montantTotal = sesFactures.map(facture => facture.montantFcfa).sum
  RecapAnnuel(abonne, sesFactures.length, moisManquants, consommationTotale, montantTotal)

// Compare la consommation d'un relevé à l'avancée de l'index depuis le mois précédent
private def controlerIndex(releve: Releve, relevesAbonne: List[Releve]): String =
  relevesAbonne.find(autre => autre.annee == releve.annee && autre.mois == releve.mois - 1) match
    case None => "index du mois précédent absent, écart non vérifiable"
    case Some(precedent) =>
      val ecart = releve.index - precedent.index
      if ecart == releve.consommation then "confirmé par l'index : consommation réellement anormale"
      else s"non confirmé par l'index (écart de $ecart) : compteur ou relevé à contrôler"

// Détection des mois bizarres
// Par abonné : un mois est anormal si sa consommation atteint au moins facteur × médiane des consommations de cet abonné. 
// Médiane nulle -> aucune anomalie pour cet abonné (pas de division par zéro).
def detecterConsommationsAnormales(releves: List[Releve], facteur: Double): List[Anomalie] =
  val piles = releves.groupBy(_.abonne).toList.sortBy(_._1)
  piles.flatMap { case (abonne, relevesAbonne) =>
    val consommations = relevesAbonne.map(releve => releve.consommation)
    val m = mediane(consommations)
    if m <= 0 then Nil
    else
      val seuil = facteur * m
      val moisAnormaux = relevesAbonne.filter(releve => releve.consommation >= seuil).sortBy(releve => (releve.annee, releve.mois))
      moisAnormaux.map(releve => Anomalie(abonne, releve.annee, releve.mois, TypeAnomalie.ConsommationElevee, releve.numeroLigne,
          f"${releve.consommation} kWh = ${releve.consommation / m}%.2f × la médiane $m".replace('.', ',') + " ; " + controlerIndex(releve, relevesAbonne)))
  }

// Production du rapport 
// On ne garde que parametres.annee 
def produireRapport(lecture: ResultatLecture, parametres: Parametres): Rapport =
  val relevesDeLAnnee = lecture.releves.filter(releve => releve.annee == parametres.annee)
// detecterRemisesAZero sur les relevés bruts 
  val anomaliesCompteur = detecterRemisesAZero(relevesDeLAnnee)
// retirerDoublons,les écartés deviennent des anomalies DoublonEcarte
  val (relevesGardes, relevesEcartes) = retirerDoublons(relevesDeLAnnee) 
  val anomaliesDoublon = relevesEcartes.map(releve =>
    Anomalie(releve.abonne, releve.annee, releve.mois, TypeAnomalie.DoublonEcarte, releve.numeroLigne, s"index ${releve.index}, ${releve.consommation} kWh, non facturé"))
 // On facture 
  val factures = relevesGardes.map(releve => facturer(releve, parametres.bareme))
// On detecte les consommations anormales sur les relevés gardés 
  val anomaliesElevees = detecterConsommationsAnormales(relevesGardes, parametres.facteurAnomalie)
// On fait un récapitulatif par abonné connu, dans l'ordre des paramètres.
  val recapitulatifs = parametres.abonnesConnus.map(abonne => recapitulerAbonne(abonne, parametres.annee, factures))
  Rapport(factures, recapitulatifs, anomaliesCompteur ++ anomaliesDoublon ++ anomaliesElevees, lecture.rejets)

// Fonction pour rendre le rapport lisible pour l'humain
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
