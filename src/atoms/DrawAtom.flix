pub mod DrawAtom {
    pub enum DrawAtom {
        case Root,
        case Trivial1,
        case Trivial2,
        case Regular(Int64, Sign, Simplify),
        case Edge(Int64, Sign)
    }

    pub enum Sign {
        case Positive,
        case Negative
    }

    pub enum Simplify {
        case Yes,
        case No
    }
}
