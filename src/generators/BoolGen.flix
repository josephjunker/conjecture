pub mod BoolGen {
    use DrawAtom.Regular
    use DrawAtom.Trivial2
    use DrawAtom.Trivial1
    pub enum BoolGen(Bool)

    def cutoff(): Int64 = Int64.maxValue() / 2i64

    pub def basic(): BoolGen = BoolGen(true)

    pub def shrinkingTowards(target: Bool): BoolGen = BoolGen(target)

    pub def produce(gen: BoolGen, atom: DrawAtom): Bool = {
        let BoolGen(shrinkTarget) = gen;
        match atom {
            case Trivial1 => shrinkTarget
            case Trivial2 => shrinkTarget
            case Regular(magnitude, _, _) =>
                if (magnitude > cutoff()) not shrinkTarget else shrinkTarget
            case _ => not shrinkTarget
        }
    }
}
