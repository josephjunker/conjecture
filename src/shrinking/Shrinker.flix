pub mod Shrinker {
    use Shrinker.ShrinkResults
    use Fixpoint3.Counter
    use Shrinker.ShrinkResults.ShrinkResults
    use History.History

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
        counterexample: Counterexample[a],
        useFineReductions: Bool
    ): ShrinkResults[a] = {
        ???
    }
}
