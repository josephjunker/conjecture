mod TestProperty {
    use Assert.assertEq
    use Math.Random

    @Test
    def assertBooleanReflexivity(): Unit \ { Assert, Random } = {
        let boolGen = () -> Gen.getBool();
        Property.runProperty(boolGen, bool -> assertEq(expected = bool, bool))
    }

    def _assertAllBooleansAreTrue_findsError(): Unit \ { Assert, Random } = {
        let boolGen = () -> Gen.getBool();
        Property.runProperty(boolGen, bool -> assertEq(expected = true, bool))
    }
}
