pub mod AtomSource {
    use DrawAtom.{Trivial1, Trivial2, Regular, Edge, Sign, Simplify}
    use Math.Random
    pub def getAtom(): DrawAtom \ { Random } = {
        let index = Random.randomFloat64();
        match index {
            case _ if index < 0.02 => Trivial1
            case _ if index < 0.04 => Trivial2
            case _ if index < 0.95 => Regular(
                Int64.abs(Random.randomInt64()),
                randomSign(),
                Simplify.No
            )
            case _ => Edge(Int64.abs(Random.randomInt64()), randomSign())
        }
    }

    def randomBoolean(): Bool \ { Random } = {
        Random.randomFloat64() > 0.5
    }

    def randomSign(): Sign \ { Random } = {
        if (randomBoolean()) Sign.Negative else Sign.Positive
    }
}
