use Replaying.InvalidGeneratorDetected
use Replaying.SourceDepleted
use History.History
use Property.Property
use Gen.Generator
pub mod Property {
    use Shrinker.ShrinkResults.ShrinkResults
    use Shrinker.ShrinkResults
    use Net.HttpLayer.urlEncode
    use Replaying.InvalidGeneratorDetected
    use Replaying.SourceDepleted
    use Gen.Generator
    use Math.Random
    use History.History
    use Counterexample.Counterexample
    use RichString.{red, cyan, text, bold, yellow}
    use Debug.dprintln

    pub type alias Property[a] = a -> Unit \ Assert

    pub def runProperty(gen: Generator[a], prop: Property[a]): Unit \ { Random, Assert }
        with ToString[a] = {
        let runCount = 100;
        runMany(gen, prop, runCount)
    }

    def runMany(gen: Generator[a], prop: Property[a], times: Int32): Unit \ { Random, Assert }
        with ToString[a] = {
        dprintln("what the hell");
        if (times <= 0)
            ()
        else {
            dprintln("Run ${times}");
            runOnce(gen, prop);
            runMany(gen, prop, times - 1)
        }
    }

    def runOnce(gen: Generator[a], prop: Property[a]): Unit \ { Random, Assert } with ToString[a] = {
        let history = run {
            let _ = gen(); ()
        } with Recording.handleGen;

        let runResult = runCapturingAssertions(gen, prop, history);
        match runResult {
            case RunResult.Pass => {
                dprintln("RunResult: Pass"); ()
            }
            case RunResult.SourceDepleted => {
                dprintln("RunResult: SourceDepleted");
                Assert.assert(
                    false,
                    RichString.fromString("Nondeterminism was detected in the generator")
                );
                ()
            }
            case RunResult.InvalidGenerator(msg) => {
                dprintln("RunResult: InvalidGenerator");
                Assert.assert(
                    false,
                    RichString.fromString("An error was detected in the generator: " ++ msg)
                );
                ()
            }
            case RunResult.Failure(counterexample) => {
                dprintln("RunResult: Failure");
                let tryReproduce = hist -> {
                    match runCapturingAssertions(gen, prop, hist) {
                        case RunResult.Failure(c) => Some(c)
                        case _                    => None
                    }
                };
                let minimal = Shrinker.shrink(tryReproduce, counterexample);
                throwFinalError(minimal)
            }
        }
    }

    def throwFinalError(shrunk: ShrinkResults[a]): Unit \ Assert with ToString[a] = {
        let ShrinkResults(Counterexample(innerError, value, _), shrunkCount) = shrunk;
        Assert.assert(
            false,
            red("Property failed\n\n")
                + text("Shrunk ")
                + text(shrunkCount)
                + text(" times\n")
                + text("Assertion error:\n")
                + innerError
                + text("\nCounterexample:\n")
                + yellow("${value}")
        )
    }

    enum RunResult[a] {
        case Pass,
        case Failure(Counterexample[a]),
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
                    case None => RunResult.Pass
                    case Some(msg) => RunResult.Failure(
                        Counterexample(msg, value, Trace(trace))
                    )
                }
            }
        }
    }
}
