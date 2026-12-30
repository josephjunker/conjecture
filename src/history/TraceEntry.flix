pub mod TraceEntry {
    pub enum TraceEntry with Eq, Order, ToString {
        case Right(DrawAtom), Down
    }

    pub def isRight(entry: TraceEntry): Bool = match entry {
        case Right(_) => true
        case Down     => false
    }
}
