pub mod Recording {
    use Math.Random

    pub def handleGen(f: Unit -> Unit \ Gen): RoseTree[List[DrawAtom]] \ Random = region rc {
        let recorder = Ref.fresh(rc, Recorder.create());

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
            def getFloat64(resume) = {
                let result = mapAtom2(recorder, FloatGen64.produce(FloatGen64.basic()));
                resume(result)
            }
            def getFloat64With(fn, resume) = {
                let gen = fn(FloatGen64.basic());
                let result = mapAtom2(recorder, FloatGen64.produce(gen));
                resume(result)
            }
            def z_do_not_use_ascend(resume) = {
                Ref.put(Recorder.ascend(Ref.get(recorder)), recorder);
                resume()
            }
            def z_do_not_use_descend(resume) = {
                Ref.put(Recorder.descend(Ref.get(recorder)), recorder);
                resume()
            }
        };
        Recorder.toTree(Ref.get(recorder))
    }

    def mapAtom(
        recorder: Ref[Recorder[DrawAtom], rc],
        fn: DrawAtom -> a
    ): a \ { Read[rc], Write[rc], Random } = {
        let atom = AtomSource.getAtom();
        Ref.put(Recorder.push(Ref.get(recorder), atom), recorder);
        fn(atom)
    }

    def mapAtom2(
        recorder: Ref[Recorder[DrawAtom], rc],
        fn: DrawAtom -> DrawAtom -> a
    ): a \ { Read[rc], Write[rc], Random } = {
        let atom1 = AtomSource.getAtom();
        let atom2 = AtomSource.getAtom();
        Ref.put(
            Recorder.push(Recorder.push(Ref.get(recorder), atom1), atom2),
            recorder
        );
        fn(atom1, atom2)
    }
}
