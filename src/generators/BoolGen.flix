pub mod BoolGen {
    use DrawAtom.Regular
    use DrawAtom.Trivial2
    use DrawAtom.Trivial1
    use DrawAtom.Edge
    pub enum BoolGen({
        shrinkingTowards = Bool
    })

    def cutoff(): Int64 = Int64.maxValue() / 2i64

    pub def basic(): BoolGen = BoolGen({
        shrinkingTowards = false
    })

    pub def shrinkTowards(towards: Bool, _: BoolGen): BoolGen = {
        BoolGen({shrinkingTowards = towards})
    }

    pub def produce(gen: BoolGen, atom: DrawAtom): Bool = {
        let BoolGen({shrinkingTowards}) = gen;
        match atom {
            case Trivial1 => shrinkingTowards
            case Trivial2 => shrinkingTowards
            case Regular(magnitude, _, _) =>
                if (magnitude > cutoff()) not shrinkingTowards else shrinkingTowards
            case Edge(_, _) => not shrinkingTowards
        }
    }
}
