//> using scala 3.10.1
// Types partagés par les trois parties (voir le jalon 1)

// ----- Lecture -----

case class Releve(numeroLigne: Int, abonne: String, annee: Int, mois: Int,
                  index: Int, consommation: Int)

enum MotifRejet(val libelle: String):
  case ColonneManquante         extends MotifRejet("colonne manquante")
  case ColonneEnTrop            extends MotifRejet("colonne en trop")
  case AbonneInconnu            extends MotifRejet("abonné inconnu")
  case DateAbsente              extends MotifRejet("date absente")
  case DateInvalide             extends MotifRejet("date invalide (format, mois ou jour)")
  case IndexAbsent              extends MotifRejet("index absent")
  case IndexNonNumerique        extends MotifRejet("index non numérique ou négatif")
  case ConsommationNonNumerique extends MotifRejet("consommation absente ou non numérique")
  case ConsommationNegative     extends MotifRejet("consommation négative")

case class Rejet(numeroLigne: Int, contenu: String, motif: MotifRejet)

case class ResultatLecture(releves: List[Releve], rejets: List[Rejet])

// ----- Facturation -----

// debutKwh : consommation à partir de laquelle le prix de la tranche s'applique
case class Tranche(debutKwh: Int, prixFcfaParKwh: Int)

case class Bareme(tranches: List[Tranche], redevanceFixeFcfa: Int, tvaPourcent: Int)

case class Facture(abonne: String, annee: Int, mois: Int,
                   consommation: Int, montantFcfa: Long)

// ----- Analyse -----

enum TypeAnomalie(val libelle: String):
  case CompteurRemplace   extends TypeAnomalie("index remis à zéro (compteur remplacé)")
  case ConsommationElevee extends TypeAnomalie("consommation anormalement élevée")
  case DoublonEcarte      extends TypeAnomalie("relevé écarté : même abonné, même mois")

case class Anomalie(abonne: String, annee: Int, mois: Int,
                    genre: TypeAnomalie, numeroLigne: Int, explication: String)

case class RecapAnnuel(abonne: String, nbMois: Int, moisManquants: List[Int],
                       consommationTotale: Int, montantTotalFcfa: Long)

case class Parametres(abonnesConnus: List[String], annee: Int,
                      bareme: Bareme, facteurAnomalie: Double)

case class Rapport(factures: List[Facture], recapitulatifs: List[RecapAnnuel],
                   anomalies: List[Anomalie], rejets: List[Rejet])
