pub mod Property {
    use Net.HttpLayer.urlEncode
    use Replaying.InvalidGeneratorDetected
    use Replaying.SourceDepleted
    use Gen.Generator
    use Math.Random
    use History.History

    pub type alias Property[a] = a -> Unit \ Assert

    pub def runProperty(gen: Generator[a], prop: Property[a]): Unit \ { Random, Assert } = {
        let runCount = 100;
        runMany(gen, prop, runCount)
    }

    def runMany(gen: Generator[a], prop: Property[a], times: Int32): Unit \ { Random, Assert } = {
        runOnce(gen, prop);
        runMany(gen, prop, times - 1)
    }

    def runOnce(gen: Generator[a], prop: Property[a]): Unit \ { Random } = {
        let history = run {
            let _ = gen(); ()
        } with Recording.handleGen;

        let _ = runCapturingAssertions(gen, prop, history); ()
    }

    enum RunResult[a] {
        case Pass,
        case Failure(RichString, a, RoseTree[List[TraceEntry]]),
        case SourceDepleted,
        case InvalidGenerator(String)
    }

    enum GenerationResult[a] {
        case Success(a, RoseTree[List[TraceEntry]]),
        case SourceDepleted,
        case InvalidGenerator(String)
    }

    def runGeneration(gen: Generator[a], history: History): GenerationResult[a] = {
        region rc {
            let genned = Ref.fresh(rc, None);
            let traceRef = Ref.fresh(rc, None);
            let sourceWasDepleted = Ref.fresh(rc, false);
            let invalidGeneratorError = Ref.fresh(rc, None);
            run {
                let trace = run {
                    let generated = gen();
                    Ref.put(Some(generated), genned)
                } with Replaying.handleGen(history);
                Ref.put(Some(trace), traceRef);
                ()
            } with handler SourceDepleted {
                def thro(_) = {
                    Ref.put(true, sourceWasDepleted); ()
                }
            }
              with handler InvalidGeneratorDetected {
                def thro(msg, _) = {
                    Ref.put(Some(msg), invalidGeneratorError); ()
                }
            };
            match (Ref.get(invalidGeneratorError), Ref.get(sourceWasDepleted)) {
                case (Some(err), _) => GenerationResult.InvalidGenerator(err)
                case (_, true) => GenerationResult.SourceDepleted
                case _ => match (Ref.get(genned), Ref.get(traceRef)) {
                    case (Some(a), Some(t)) => GenerationResult.Success(a, t)
                    case _                  => unreachable!()
                }
            }
        }
    }

    def runCapturingAssertions(
        gen: Generator[a],
        prop: Property[a],
        history: History
    ): RunResult[a] = {
        match runGeneration(gen, history) {
            case GenerationResult.SourceDepleted => RunResult.SourceDepleted
            case GenerationResult.InvalidGenerator(err) => RunResult.InvalidGenerator(err)
            case GenerationResult.Success(value, trace) => {
                let err = run {
                    prop(value); None
                } with handler Assert {
                    def assert(_, msg, _) = {
                        Some(msg)
                    }
                };
                match err {
                    case None      => RunResult.Pass
                    case Some(msg) => RunResult.Failure(msg, value, trace)
                }
            }
        }
    }
}
