pub mod Replaying {
    use Replaying.InvalidGeneratorDetected
    use Fs.FileSystem.list
    use Replaying.SourceDepleted
    use Math.Random

    pub eff SourceDepleted {
        def thro(): DrawAtom
    }

    pub eff InvalidGeneratorDetected {
        def thro(msg: String): HistoryZipper
    }

    pub def handleGen(
        history: RoseTree[List[DrawAtom]],
        f: Unit -> a \ ef
    ): (a, RoseTree[List[TraceEntry]]) \ ef
        + {
            SourceDepleted,
            InvalidGeneratorDetected
        } - Gen = region rc {
        let recorder = Ref.fresh(rc, Recorder.create());
        let historyZipper = Ref.fresh(
            rc,
            HistoryZipper.fromTree(history)
        );

        def nextAtom(): DrawAtom \ { SourceDepleted, Read[rc], Write[rc] } = {
            let zipper = Ref.get(historyZipper);
            let atom = match HistoryZipper.next(zipper) {
                case None => SourceDepleted.thro()
                case Some((newZipper, result)) => {
                    Ref.put(newZipper, historyZipper);
                    Ref.put(
                        Recorder.push(Ref.get(recorder), TraceEntry.Right(result)),
                        recorder
                    );
                    result
                }
            };
            atom
        };

        let generated = run {
            f()
        } with handler Gen {
            def getBool(_, resume) = {
                let gen = BoolGen.basic();
                let result = BoolGen.produce(gen, nextAtom());
                resume(result)
            }
            def getBoolWith(fn, resume) = {
                let gen = fn(BoolGen.basic());
                let result = BoolGen.produce(gen, nextAtom());
                resume(result)
            }
            def getInt64(resume) = {
                let gen = IntGen64.basic();
                let result = IntGen64.produce(gen, nextAtom());
                resume(result)
            }
            def getInt64With(fn, resume) = {
                let gen = fn(IntGen64.basic());
                let result = IntGen64.produce(gen, nextAtom());
                resume(result)
            }
            def getFloat64(resume) = {
                let gen = FloatGen64.basic();
                let result = FloatGen64.produce(gen, nextAtom(), nextAtom());
                resume(result)
            }
            def getFloat64With(fn, resume) = {
                let gen = fn(FloatGen64.basic());
                let result = FloatGen64.produce(gen, nextAtom(), nextAtom());
                resume(result)
            }
            def z_do_not_use_ascend(resume) = {
                let zipper = Ref.get(historyZipper);
                Ref.put(Recorder.ascend(Ref.get(recorder)), recorder);
                match HistoryZipper.up(zipper) {
                    // Impossible unless someone called ascend manually
                    case None => {
                        let _ = InvalidGeneratorDetected.thro(
                            "Failure: Looks like someone called z_do_not_use_ascend"
                        );
                        ()
                    }
                    case Some(newZipper) => Ref.put(newZipper, historyZipper)
                };
                resume()
            }
            def z_do_not_use_descend(resume) = {
                let zipper = Ref.get(historyZipper);
                let newRecorder = Recorder.descend(
                    Recorder.push(Ref.get(recorder), TraceEntry.Down)
                );
                Ref.put(newRecorder, recorder);
                match HistoryZipper.down(zipper) {
                    // Impossible unless someone called descend manually
                    case None => {
                        let _ = InvalidGeneratorDetected.thro(
                            "Failure: Looks like someone called z_do_not_use_descend"
                        );
                        ()
                    }
                    case Some(newZipper) => Ref.put(newZipper, historyZipper)
                };
                resume()
            }
        };

        (generated, Recorder.toTree(Ref.get(recorder)))
    }
}
