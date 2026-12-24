// Calcul du montant de la facture, en FCFA, toutes taxes comprises.
// Le debutKwh d'une tranche est la consommation à partir de laquelle son prix s'applique :
// Tranche(0, 90), Tranche(50, 110), Tranche(150, 135).
// Chaque tranche ne facture que les kWh compris entre son début et le début de la suivante.
// Tout reste en entiers : la division finale tronque, comme dans la séance 1.
def calculerMontant(consommation: Int, bareme: Bareme): Long =
  val tranches = bareme.tranches.sortBy(tranche => tranche.debutKwh)
  // La dernière tranche n'a pas de suivante : elle s'arrête à la consommation.
  val finsDeTranche = tranches.drop(1).map(tranche => tranche.debutKwh) :+ consommation
  val coutConsommation = tranches.zip(finsDeTranche).map { case (tranche, fin) =>
    val kwhDansLaTranche = (consommation.min(fin) - tranche.debutKwh).max(0)
    kwhDansLaTranche.toLong * tranche.prixFcfaParKwh
  }.sum
  (coutConsommation + bareme.redevanceFixeFcfa) * (100 + bareme.tvaPourcent) / 100

// Facture d'un relevé
def facturer(releve: Releve, bareme: Bareme): Facture =
  Facture(releve.abonne, releve.annee, releve.mois, releve.consommation,
    calculerMontant(releve.consommation, bareme))

// Sépare les relevés en (gardés, écartés), dans leur ordre d'origine.
// Pour un même abonné et un même mois, on garde la première ligne du fichier.
def retirerDoublons(releves: List[Releve]): (List[Releve], List[Releve]) =
  val lignesGardees = releves
    .groupBy(releve => (releve.abonne, releve.annee, releve.mois))
    .values
    .map(memeMois => memeMois.map(releve => releve.numeroLigne).min)
    .toSet
  releves.partition(releve => lignesGardees.contains(releve.numeroLigne))

// Un index de compteur ne peut qu'augmenter : s'il baisse d'un relevé au suivant
// chez un même abonné, le compteur a été remplacé.
// À appeler avant retirerDoublons, sinon la ligne à l'index 0 a déjà disparu.
def detecterRemisesAZero(releves: List[Releve]): List[Anomalie] =
  val relevesParAbonne = releves.groupBy(releve => releve.abonne).toList.sortBy(_._1)
  relevesParAbonne.flatMap { case (abonne, relevesAbonne) =>
    val chronologiques = relevesAbonne.sortBy(releve => (releve.annee, releve.mois, releve.numeroLigne))
    chronologiques.zip(chronologiques.drop(1)).collect {
      case (precedent, suivant) if suivant.index < precedent.index =>
        Anomalie(abonne, suivant.annee, suivant.mois, TypeAnomalie.CompteurRemplace, suivant.numeroLigne,
          s"l'index passe de ${precedent.index} à ${suivant.index}")
    }
  }
