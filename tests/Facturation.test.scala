//> using test.dep org.scalameta::munit:1.1.0

class FacturationTest extends munit.FunSuite:

  // Barème de la séance 1
  val bareme = Bareme(List(Tranche(0, 90), Tranche(50, 110), Tranche(150, 135)), 1000, 18)

  // ----- calculerMontant -----

  test("calculerMontant : consommation dans la première tranche") {
    assertEquals(calculerMontant(40, bareme), 5428L)
  }

  test("calculerMontant : consommation sur les trois tranches") {
    assertEquals(calculerMontant(200, bareme), 27435L)
  }

  test("calculerMontant : cas limite, une consommation nulle paie la redevance") {
    assertEquals(calculerMontant(0, bareme), 1180L)
  }
