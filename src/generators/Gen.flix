pub mod Gen {
    use Math.Random
    pub eff Gen {
        def getBool(): Bool
    }
    pub def handleGen(f: Unit -> a \ ef): Unit -> a \ (ef - Gen) + Random = {
        _ ->
            run {
                f()
            } with handler Gen {
                def getBool(_, resume) = {
                    let result = BoolGen.produce(BoolGen.basic(), AtomSource.getAtom());
                    resume(result)
                }
            }
    }
}
