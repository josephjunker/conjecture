pub mod Gen {
    use Math.Random
    pub eff Gen {
        def getBool(): Bool
        def getBoolWith(f: BoolGen -> BoolGen): Bool
        def getInt64(): Int64
        def getInt64With(f: IntGen64 -> IntGen64): Int64

        ///
        /// Do not call this; everything will break
        ///
        def ascend(): Unit

        ///
        /// Do not call this; everything will break
        ///
        def descend(): Unit
    }

    def mapAtom(recorder: Ref[AtomRecorder, rc], fn: DrawAtom -> a): a \ { Read[rc], Write[rc], Random } = {
        let atom = AtomSource.getAtom();
        Ref.put(AtomRecorder.push(Ref.get(recorder), atom), recorder);
        fn(atom)
    }

    pub def runGen(f: Unit -> Unit \ Gen): RoseTree[List[DrawAtom]] \ Random = region rc {
        let recorder = Ref.fresh(rc, AtomRecorder.create());

        run {
            f()
        } with handler Gen {
            def getBool(_, resume) = {
                let result = mapAtom(recorder, BoolGen.produce(BoolGen.basic()));
                resume(result)
            }
            def getBoolWith(fn, resume) = {
                let gen = fn(BoolGen.basic());
                let result = mapAtom(recorder, BoolGen.produce(gen));
                resume(result)
            }
            def getInt64(resume) = {
                let result = mapAtom(recorder, IntGen64.produce(IntGen64.basic()));
                resume(result)
            }
            def getInt64With(fn, resume) = {
                let gen = fn(IntGen64.basic());
                let result = mapAtom(recorder, IntGen64.produce(gen));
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
