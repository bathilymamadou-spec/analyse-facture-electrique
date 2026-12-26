// Fonction qui calcule montant de la facture
def calculerMontant(consommation: Int, bareme: Bareme): Long =
  val tranches = bareme.tranches.sortBy(tranche => tranche.debutKwh)
  val finsDeTranche = tranches.drop(1).map(tranche => tranche.debutKwh) :+ consommation
  val couples = tranches.zip(finsDeTranche)  //Couple composé de la tranche et de sa fin
  //Liste des coûts par tranche
  val couts = couples.map { case (tranche, fin) =>
    val kwhDansLaTranche = (consommation.min(fin) - tranche.debutKwh).max(0)
    kwhDansLaTranche.toLong * tranche.prixFcfaParKwh
  }
  val coutConsommation = couts.sum
  //Calcul
  (coutConsommation + bareme.redevanceFixeFcfa) * (100 + bareme.tvaPourcent) / 100

// Facture d'un relevé
def facturer(releve: Releve, bareme: Bareme): Facture =
  Facture(releve.abonne, releve.annee, releve.mois, releve.consommation,
    calculerMontant(releve.consommation, bareme))

// Sépare les relevés dans leur ordre d'origine.
def retirerDoublons(releves: List[Releve]): (List[Releve], List[Releve]) =
  val groupes = releves.groupBy(releve => (releve.abonne, releve.annee, releve.mois))
  val relevesParMois = groupes.values
  val premieresLignes = relevesParMois.map(memeMois => memeMois.map(releve => releve.numeroLigne).min)
  val lignesGardees = premieresLignes.toSet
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
