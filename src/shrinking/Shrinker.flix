pub mod Shrinker {
    use Shrinker.ShrinkResults
    use Shrinker.ShrinkResults.ShrinkResults
    use History.History
    use DrawAtom.{Sign, Simplify, Regular}
    use DrawAtom.Sign.{Positive, Negative}
    use DrawAtom.Simplify.{Yes, No}

    pub enum ShrinkResults[a](Counterexample[a], Int32)

    pub def shrink(
        tryReproduce: History -> Option[Counterexample[a]],
        initial: Counterexample[a]
    ): Counterexample[a] = {
        let lastShrinkResults = ShrinkResults(initial, 0);
        let currentShrinkResults = ???;
        ???
    }

    def _doShrinkingPass(
        counterexample: Counterexample[a],
        useFineReductions: Bool
    ): ShrinkResults[a] = { ??? }

    def _doAtomShrinkingPass(
        initialCounterexample: Counterexample[a],
        useFineReductions: Bool
    ): ShrinkResults[a] = {
        def recursive(counterExample: Counterexample[a], index: Int32): ShrinkResults[a] = {
            ???
        };
        recursive(initialCounterexample, 0)
    }

    def simplifyFlags(magnitude: Int64, sign: Sign, simplify: Simplify): Stream[DrawAtom, {}] = {
        match (sign, simplify) {
            case (Positive, Yes) => Stream.empty()
            case (Negative, No) => Stream.fromList(
                List#{
                    Regular(magnitude, Positive, Yes),
                    Regular(magnitude, Positive, No),
                    Regular(magnitude, Negative, Yes)
                }
            )
            case _ => Stream.of(Regular(magnitude, Positive, Yes))
        }
    }
}
