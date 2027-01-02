pub mod Shrinker {
    use Shrinker.shrinkAtReductionLevel
    use Foldable.count
    use Shrinker.ShrinkResults
    use Shrinker.ShrinkResults.ShrinkResults
    use History.History
    use DrawAtom.{Sign, Simplify, Trivial1, Trivial2, Regular, Edge}
    use DrawAtom.Sign.{Positive, Negative}
    use DrawAtom.Simplify.{Yes, No}
    use Debug.dprintln

    pub enum ShrinkResults[a](Counterexample[a], Int32)

    pub def shrink(
        tryReproduce: History -> Option[Counterexample[a]],
        initial: Counterexample[a]
    ): ShrinkResults[a] = {
        let coarseShrunk = shrinkAtReductionLevel(
            ShrinkResults(initial, 0),
            useFineReductions = false,
            0,
            tryReproduce
        );
        shrinkAtReductionLevel(
            coarseShrunk,
            useFineReductions = true,
            0,
            tryReproduce
        )
    }

    pub def shrinkAtReductionLevel(
        initial: ShrinkResults[a],
        level: {useFineReductions = Bool},
        count: Int32,
        tryReproduce: History -> Option[Counterexample[a]]
    ): ShrinkResults[a] = {
        // TODO: make this based on time rather than steps
        if (count > 10_000)
            initial
        else {
            let shrunk = doShrinkingPass(initial, level#useFineReductions, tryReproduce);
            let ShrinkResults(Counterexample(_, _, oldTrace), _) = initial;
            let ShrinkResults(Counterexample(_, _, newTrace), _) = shrunk;
            if (newTrace == oldTrace)
                initial
            else
                shrinkAtReductionLevel(
                    shrunk,
                    useFineReductions = level#useFineReductions,
                    count + 1,
                    tryReproduce
                )
        }
    }

    def doShrinkingPass(
        currentShrink: ShrinkResults[a],
        useFineReductions: Bool,
        tryReproduce: History -> Option[Counterexample[a]]
    ): ShrinkResults[a] = {
        doTreeShrinkingPass(
            doAtomShrinkingPass(currentShrink, useFineReductions, tryReproduce),
            tryReproduce
        )
    }

    def doTreeShrinkingPass(
        initialShrinkResults: ShrinkResults[a],
        tryReproduce: History -> Option[Counterexample[a]]
    ): ShrinkResults[a] = {
        let ShrinkResults(Counterexample(_, _, trace), count) = initialShrinkResults;

        def recursive(
            stack: List[RoseTreeZipper[List[DrawAtom]]]
        ): ShrinkResults[a] = match stack {
            case Nil => initialShrinkResults
            case Cons(zipper, remaining) => {
                let subtrees = zipper |> RoseTreeZipper.focus |> RoseTree.subtrees;
                let candidates = List.map(
                    RoseTreeZipper.replaceCurrentSubtree(zipper) >> RoseTreeZipper.toTree,
                    subtrees
                );
                match findSubtreeFailure(candidates, tryReproduce) {
                    case None          => recursive(remaining)
                    case Some(failure) => ShrinkResults(failure, count + 1)
                }
            }
        };

        let contexts = trace
            |> Trace.toHistory
            |> RoseTreeZipper.fromTree
            |> RoseTreeZipper.getContexts;

        recursive(contexts)
    }

    def findSubtreeFailure(
        candidates: List[History],
        tryReproduce: History -> Option[Counterexample[a]]
    ): Option[Counterexample[a]] = {
        match candidates {
            case Nil => None
            case Cons(item, tail) => match tryReproduce(item) {
                case None                 => findSubtreeFailure(tail, tryReproduce)
                case Some(counterexample) => Some(counterexample)
            }
        }
    }

    def doAtomShrinkingPass(
        initialShrinkResults: ShrinkResults[a],
        useFineReductions: Bool,
        tryReproduce: History -> Option[Counterexample[a]]
    ): ShrinkResults[a] = {
        def recursive(currentResults: ShrinkResults[a], index: Int32): ShrinkResults[a] = {
            dprintln("In doAtomShrinkingPass, index: ${index}");
            let ShrinkResults(Counterexample(_, _, trace), count) = currentResults;
            if (index >= Trace.atomCount(trace)) {
                dprintln("returning from doAtomShrinkingPass");
                currentResults
            } else {
                let maybeShrunkStream = getTargetAtomShrinks(trace, index, useFineReductions)
                    |> Stream.map(tryReproduce)
                    |> Stream.filter(option -> not Option.isEmpty(option))
                    |> Stream.filterMap(x -> x);
                dprintln("going to call first()");
                let maybeShrunk = Stream.first(maybeShrunkStream);
                dprintln("called first()");
                match maybeShrunk {
                    case None => recursive(currentResults, index + 1)
                    case Some(counterexample) => {
                        recursive(ShrinkResults(counterexample, count + 1), index + 1)
                    }
                }
            }
        };
        recursive(initialShrinkResults, 0)
    }

    def getTargetAtomShrinks(
        trace: Trace,
        targetAtomIndex: Int32,
        useFineReductions: Bool
    ): Stream[History] = {
        dprintln("In getTargetAtomShrinks");
        def replaceFocus(zipper: TraceZipper, atom: DrawAtom): Stream[TraceZipper] = {
            let result = match TraceZipper.replace(zipper, atom) {
                case None            => Stream.empty()
                case Some(newZipper) => Stream.of(newZipper)
            };
            result
        };
        let maybeZipper = TraceZipper.fromTrace(trace)
            |> TraceZipper.chaseToAtomIndex(targetAtomIndex);
        let shrunkZippers = match maybeZipper {
            case None => Stream.empty()
            case Some(zipper) => match TraceZipper.focus(zipper) {
                case None => Stream.empty()
                case Some(atom) => {
                    let atomShrunkStream = shrinkAtom(atom, useFineReductions);
                    dprintln("about to flatMap");
                    let result = Stream.flatMap(
                        smallAtom -> replaceFocus(zipper, smallAtom),
                        atomShrunkStream
                    );
                    dprintln("done with flatMap");
                    result
                }
            }
        };
        dprintln("got shrunkZippers, going to map them");
        let result = shrunkZippers
            |> Stream.map(zipper -> zipper |> TraceZipper.toTrace |> Trace.toHistory);
        dprintln("returning from getTargetAtomShrinks");
        result
    }

    def shrinkAtom(atom: DrawAtom, useFineReductions: Bool): Stream[DrawAtom] =
        dprintln("In shrinkAtom, with atom ${atom}");
        match atom {
            case Trivial1 => Stream.empty()
            case Trivial2 => Stream.of(Trivial1)
            case Regular(magnitude, sign, simplify) =>
                shrinkRegular(magnitude, sign, simplify, useFineReductions)
            case Edge(magnitude, sign) => shrinkEdge(magnitude, sign)
        }

    def shrinkRegular(
        magnitude: Int64,
        sign: Sign,
        simplify: Simplify,
        useFineReductions: Bool
    ): Stream[DrawAtom] = {
        dprintln("In shrinkRegular");
        let trivials = Stream.fromList(Trivial1 :: Trivial2 :: Nil);
        let flags = simplifyFlags(magnitude, sign, simplify);
        let coarseReductionMagnitudes = coarseReductionSchedule()
            |> Stream.map(
                reductionRatio ->
                    floatToInt(Int64.toFloat64(magnitude) / reductionRatio)
            );
        let coarseReduced = shrunkAtomsFromMagnitudes(coarseReductionMagnitudes, sign, simplify);
        dprintln("got coarseReduced");
        let fineReducedMagnitudes = if (useFineReductions) {
            dprintln("about to run fineReductionSchedule");
            let result = fineReductionSchedule(magnitude);
            dprintln("done running fineReductionSchedule");
            result
        } else {
            dprintln("useFineReductions was off");
            let intermediate = Stream.empty();
            dprintln("made an empty stream");
            intermediate
        };
        dprintln("about to compute fineReduced");
        let fineReduced = shrunkAtomsFromMagnitudes(fineReducedMagnitudes, sign, simplify);
        dprintln("computed fineReduced");

        dprintln("going to combine streams inside shrinkRegular");
        let result1 = fineReduced;
        let result2 = Stream.combine(coarseReduced, result1);
        let result3 = Stream.combine(flags, result2);
        let result4 = Stream.combine(trivials, result3);
        let result5 = result4;
        dprintln("returning from shrinkRegular");
        result5
    }

    def shrinkEdge(initialMagnitude: Int64, sign: Sign): Stream[DrawAtom] = {
        // Arbitrary choice of values. We want some sort of non-edge case
        // in general.
        let magnitudes = Stream.iterate(
            1i64,
            magnitude -> magnitude < 100_000i64,
            magnitude -> floatToInt(Int64.toFloat64(magnitude) * 1.5f64 + 3f64)
        );
        let atoms = magnitudes
            |> Stream.flatMap(
                magnitude ->
                    Stream.combine(
                        simplifyFlags(magnitude, Sign.Negative, Simplify.No),
                        Stream.of(Regular(magnitude, Sign.Negative, Simplify.No))
                    )
            );
        let trivials = Stream.fromList(Trivial1 :: Trivial2 :: Nil);
        let flag = if (sign == Sign.Negative)
            Stream.of(Edge(initialMagnitude, Sign.Positive))
        else
            Stream.empty();
        Stream.combine(Stream.combine(trivials, atoms), flag)
    }

    def coarseReductionSchedule(): Stream[Float64] = {
        // This choice of values is relatively arbitrary
        Stream.fromList(
            List#{
                1000f64,
                500f64,
                100f64,
                20f64,
                10f64,
                2f64,
                1.5f64,
                1.4f64,
                1.25f64,
                1.1f64,
                1.05f64,
                1.01f64,
                1.001f64,
                1.0001f64
            }
        )
    }

    def fineReductionSchedule(magnitude: Int64): Stream[Int64] = {
        dprintln("entering findReductionSchedule");
        let countingUp = Stream.iterate(
            0i64,
            i -> i < magnitude and i < 100i64,
            i -> i + 1i64
        );
        let countingDown = Stream.iterate(
            magnitude,
            newMagnitude -> magnitude - newMagnitude < 100i64,
            i -> i - 1i64
        );
        dprintln("going to call combine in findReductionSchedule");
        Stream.combine(countingUp, countingDown)
    }

    def shrunkAtomsFromMagnitudes(
        magnitudes: Stream[Int64],
        sign: Sign,
        simplify: Simplify
    ): Stream[DrawAtom] = {
        dprintln("entering shrunkAtomsFromMagnitudes");
        let result = magnitudes
            |> Stream.flatMap(
                magnitude ->
                    Stream.combine(
                        simplifyFlags(magnitude, sign, simplify),
                        Stream.of(Regular(magnitude, sign, simplify))
                    )
            );
        dprintln("leaving shrunkAtomsFromMagnitudes");
        result
    }

    def simplifyFlags(magnitude: Int64, sign: Sign, simplify: Simplify): Stream[DrawAtom] = {
        match (sign, simplify) {
            case (Positive, Yes) => Stream.empty()
            case (Negative, No) => Stream.fromList(
                List#{
                    Regular(magnitude, Positive, Yes),
                    Regular(magnitude, Positive, No),
                    Regular(magnitude, Negative, Yes)
                }
            )
            case _ => Stream.of(Regular(magnitude, Positive, Yes))
        }
    }

    def floatToInt(float: Float64): Int64 = {
        Float64.clampToInt64(
            min = Int64.minValue(),
            max = Int64.maxValue(),
            nanValue = 0i64,
            float
        )
    }

}
