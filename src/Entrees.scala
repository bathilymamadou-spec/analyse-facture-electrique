import java.io.IOException
import scala.io.Source

// Bords impurs : les seules fonctions du programme qui lisent un fichier ou affichent.

// Lit toutes les lignes du fichier, en-tête compris.
// Right(lignes) si la lecture réussit, Left(message) sinon.
def lireFichier(chemin: String): Either[String, List[String]] =
  try
    val source = Source.fromFile(chemin, "UTF-8")
    val texte = source.mkString
    source.close()
    Right(texte.linesIterator.toList)
  catch
    case erreur: IOException => Left(s"Impossible de lire le fichier : $chemin")

// Barème de la séance 1 et abonnés du fichier fourni.
// Un mois est anormal à partir de 2 fois la médiane de l'abonné.
val parametresReels: Parametres = Parametres(
  abonnesConnus = List("Fatou NDIAYE", "Ousmane FALL", "Aminata SARR"),
  annee = 2025,
  bareme = Bareme(
    tranches = List(Tranche(0, 90), Tranche(50, 110), Tranche(150, 135)),
    redevanceFixeFcfa = 1000,
    tvaPourcent = 18),
  facteurAnomalie = 2.0)

// Point d'entrée : lit, délègue tout le calcul aux fonctions pures, puis affiche.
@main def lancer(chemin: String): Unit =
  lireFichier(chemin) match
    case Left(erreur) => Console.err.println(erreur)
    case Right(lignes) =>
      val lecture = lireReleves(lignes, parametresReels.abonnesConnus)
      val rapport = produireRapport(lecture, parametresReels)
      formaterRapport(rapport).foreach(ligne => println(ligne))
      // Les relevés d'une autre année ne sont pas facturés, on le dit
      val horsAnnee = lecture.releves.filter(releve => releve.annee != parametresReels.annee)
      horsAnnee.foreach(releve => println(s"Ligne ${releve.numeroLigne} : non facturée, année ${releve.annee} non étudiée"))
