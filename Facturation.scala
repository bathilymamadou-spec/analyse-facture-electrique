// Calcul du montant de la facture, en FCFA, toutes taxes comprises.
def calculerMontant(consommation: Int, bareme: Bareme): Long =
  val tranches = bareme.tranches.sortBy(tranche => tranche.debutKwh)
  // La dernière tranche n'a pas de suivante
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

// Sépare les relevés en dans leur ordre d'origine.
// Pour un même abonné et un même mois, on garde la première ligne du fichier.
def retirerDoublons(releves: List[Releve]): (List[Releve], List[Releve]) =
  val lignesGardees = releves
    .groupBy(releve => (releve.abonne, releve.annee, releve.mois))
    .values
    .map(memeMois => memeMois.map(releve => releve.numeroLigne).min)
    .toSet
  releves.partition(releve => lignesGardees.contains(releve.numeroLigne))

// Un index de compteur ne peut qu'augmenter
def detecterRemisesAZero(releves: List[Releve]): List[Anomalie] =
  val relevesParAbonne = releves.groupBy(releve => releve.abonne).toList.sortBy(_._1)
  relevesParAbonne.flatMap { case (abonne, relevesAbonne) =>
    val chronologiques = relevesAbonne.sortBy(releve => (releve.annee, releve.mois, releve.numeroLigne))
    val paires = chronologiques.zip(chronologiques.drop(1))
    val baisses = paires.filter { case (precedent, suivant) => suivant.index < precedent.index }
    baisses.map { case (precedent, suivant) =>
      Anomalie(abonne, suivant.annee, suivant.mois, TypeAnomalie.CompteurRemplace, suivant.numeroLigne,
        s"l'index passe de ${precedent.index} à ${suivant.index}")
    }
  }
