pub mod DrawAtom {
    pub enum DrawAtom with Eq, Order, ToString {
        case Root,
        case Trivial1,
        case Trivial2,
        case Regular(Int64, Sign, Simplify),
        case Edge(Int64, Sign)
    }

    pub enum Sign with Eq, Order, ToString {
        case Positive,
        case Negative
    }

    pub enum Simplify with Eq, Order, ToString {
        case Yes,
        case No
    }
}
