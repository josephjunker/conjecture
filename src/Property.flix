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
        run {
            let (genned, trace) = run {
                gen()
            } with Replaying.handleGen(history);
            GenerationResult.Success(genned, trace)
        } with handler SourceDepleted {
            def thro(_) = GenerationResult.SourceDepleted
        }
          with handler InvalidGeneratorDetected {
            def thro(msg, _) = GenerationResult.InvalidGenerator(msg)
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
