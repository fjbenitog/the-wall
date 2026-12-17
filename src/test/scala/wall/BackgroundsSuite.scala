package wall

class BackgroundsSuite extends munit.FunSuite {

  test("six cities, one per stage in turn") {
    assertEquals(Backgrounds.all.map(_.name), Vector("London", "Paris", "Rome", "Barcelona", "Sydney", "New York"))
    assertEquals((1 to 7).map(Backgrounds.forStage(_).name), Vector("London", "Paris", "Rome", "Barcelona", "Sydney", "New York", "London"))
  }

  Backgrounds.all.foreach { city =>
    test(s"${city.name}: has its 400x300 picture") {
      val picture = Pictures.load(city.picture)
      assert(picture.isDefined, s"missing ${city.picture}")
      assertEquals(picture.map(p => (p.getWidth, p.getHeight)), Some((400, 300)))
    }
  }
}
