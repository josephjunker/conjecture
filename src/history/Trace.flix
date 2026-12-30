pub mod Trace {
    use TraceEntry.Right
    use History.History
    pub enum Trace(RoseTree[List[TraceEntry]]) with Eq, Order, ToString

    pub def toHistory(trace: Trace): History = {
        let Trace(contents) = trace;
        Functor.map(
            List.filterMap(
                entry -> match entry {
                    case TraceEntry.Right(atom) => Some(atom)
                    case TraceEntry.Down        => None
                }
            ),
            contents
        )
    }

    pub def atomCount(trace: Trace): Int32 = {
        let Trace(contents) = trace;
        Foldable.foldMap(
            Foldable.count(TraceEntry.isRight),
            contents
        )
    }
}
