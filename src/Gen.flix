pub mod Gen {
    use Math.Random
    pub eff Gen {
        def getBool(): Bool
        def getCustomBool(args: {shrinkingTowards = Bool}): Bool

        ///
        /// Do not call this; everything will break
        ///
        def ascend(): Unit

        ///
        /// Do not call this; everything will break
        ///
        def descend(): Unit
    }
    pub def runGen(f: Unit -> Unit \ Gen): RoseTree[List[DrawAtom]] \ Random = region rc {
        let recorder = Ref.fresh(rc, AtomRecorder.create());

        run {
            f()
        } with handler Gen {
            def getBool(_, resume) = {
                let atom = AtomSource.getAtom();
                Ref.put(AtomRecorder.push(Ref.get(recorder), atom), recorder);
                let result = BoolGen.produce(BoolGen.basic(), atom);
                resume(result)
            }
            def getCustomBool(opts, resume) = {
                let atom = AtomSource.getAtom();
                Ref.put(AtomRecorder.push(Ref.get(recorder), atom), recorder);
                let result = BoolGen.produce(
                    BoolGen({
                        shrinkingTowards = opts#shrinkingTowards
                    }),
                    atom
                );
                resume(result)
            }
            def ascend(resume) = {
                Ref.put(AtomRecorder.ascend(Ref.get(recorder)), recorder);
                resume()
            }
            def descend(resume) = {
                Ref.put(AtomRecorder.descend(Ref.get(recorder)), recorder);
                resume()
            }
        };
        AtomRecorder.toTree(Ref.get(recorder))
    }

    ///
    /// Call a child generator. You should almost always prefer this over
    /// calling multiple compound generation functions in a row.
    ///
    pub def call(gen: CompoundGen[a]): a \ Gen = {
        let CompoundGen(innerGen) = gen;
        descend();
        let result = innerGen();
        ascend();
        result
    }
}
