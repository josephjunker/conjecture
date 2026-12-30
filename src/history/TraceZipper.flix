pub mod TraceZipper {
    use Fs.DirList.list
    use TraceZipper.chaseToAtomIndex
    use TraceZipper.chaseToNextAtom
    use TraceZipper.chaseExitSubtree
    use TraceEntry.{Right, Down}
    ///
    /// The integer stored in the zipper is the current index of the zipper
    /// state with respect to the children list. Normally a RoseTreeZipper
    /// will forget which child we most recently accessed when the zipper
    /// moves up; in this case we need to not lose that information.
    ///
    pub enum TraceZipper(RoseTreeZipper[(Int32, Option[ListZipper[TraceEntry]])])

    pub def fromTrace(trace: Trace): TraceZipper = {
        let Trace(contents) = trace;
        TraceZipper(
            RoseTreeZipper.fromTree(
                Functor.map(
                    list -> (0, ListZipper.fromList(list)),
                    contents
                )
            )
        )
    }

    pub def right(zipper: TraceZipper): Option[TraceZipper] = {
        let TraceZipper(contents) = zipper;
        let (childIndex, maybeListZipper) = RoseTreeZipper.value(contents);
        let maybeNewListZipper = Option.flatMap(ListZipper.right, maybeListZipper);
        Option.map(
            newListZipper ->
                TraceZipper(
                    RoseTreeZipper.replaceFocus(
                        contents,
                        (childIndex, Some(newListZipper))
                    )
                ),
            maybeNewListZipper
        )
    }

    pub def down(zipper: TraceZipper): Option[TraceZipper] = {
        let TraceZipper(contents) = zipper;
        let (childIndex, _) = RoseTreeZipper.value(contents);
        let maybeChild = RoseTreeZipper.nthChild(contents, childIndex);
        match maybeChild {
            case None            => None
            case Some(newZipper) => Some(TraceZipper(newZipper))
        }
    }

    /// Note that this moves us both up AND right!
    /// This is because we don't want to re-enter a subtree after we've already used
    /// it during shrinking.
    /// It can move us up more than one level as well, in the case that the upper level
    /// we move to is also complete (i.e. the upper level has no more entries in its
    /// list)
    pub def chaseExitSubtree(zipper: TraceZipper): Option[TraceZipper] = {
        let TraceZipper(contents) = zipper;
        let maybeParentZipper = RoseTreeZipper.up(contents);
        match maybeParentZipper {
            case None => None
            case Some(parentZipper) => {
                let (oldChildIndex, oldListZipper) = RoseTreeZipper.value(parentZipper);
                match Option.flatMap(ListZipper.right, oldListZipper) {
                    case None => chaseExitSubtree(TraceZipper(parentZipper))
                    case Some(newListZipper) => Some(
                        TraceZipper(
                            RoseTreeZipper.replaceFocus(
                                parentZipper,
                                (oldChildIndex + 1, Some(newListZipper))
                            )
                        )
                    )
                }
            }
        }
    }

    ///
    /// Ensure the zipper is pointing at an atom, and progresses if it's not.
    /// Returns `None` if there are no more atoms in the tree. If the zipper
    /// is already pointing at an atom, does nothing.
    ///
    pub def chaseToNextAtom(zipper: TraceZipper): Option[TraceZipper] = {
        let TraceZipper(contents) = zipper;
        let (_, maybeListZipper) = RoseTreeZipper.value(contents);
        match maybeListZipper {
            case None => {
                // We've exhausted the atoms at this level
                let maybeAncestor = chaseExitSubtree(zipper);
                match maybeAncestor {
                    case None           => None // No more atoms in tree
                    case Some(ancestor) => chaseToNextAtom(ancestor)
                }
            }
            // We have more entries at this level
            case Some(listZipper) => match ListZipper.get(listZipper) {
                // We're already aiming at an atom; we need to do nothing
                case Right(_) => Some(zipper)

                // Our next entry is a call to a sub-generator
                case Down => {
                    match TraceZipper.down(zipper) {
                        case None => {
                            // Our sub-generator is empty. This should not happen.
                            // In case it does happen: chase to the next atom
                            let maybeAncestor = chaseExitSubtree(zipper);
                            match maybeAncestor {
                                case None           => None // No more atoms in tree
                                case Some(ancestor) => chaseToNextAtom(ancestor)
                            }
                        }
                        case Some(childZipper) =>
                            // we moved down successfully, keep going
                            chaseToNextAtom(childZipper)
                    }
                }
            }
        }
    }

    ///
    /// Invariant: if this returns `Some`, then the entry being pointed at is a `Right`
    ///
    pub def chaseToAtomIndex(zipper: TraceZipper, i: Int32): Option[TraceZipper] = {
        let maybeChasedZipper = chaseToNextAtom(zipper);
        if (i <= 0)
            maybeChasedZipper
        else
            match maybeChasedZipper {
                case None => None
                case Some(chasedZipper) => {
                    let progressed = match right(chasedZipper) {
                        case None             => chaseExitSubtree(chasedZipper)
                        case Some(movedRight) => Some(movedRight)
                    };
                    match progressed {
                        case None                   => None
                        case Some(progressedZipper) => chaseToAtomIndex(progressedZipper, i - 1)
                    }
                }
            }
    }

    pub def toTrace(zipper: TraceZipper): Trace = {
        let TraceZipper(contents) = zipper;
        Trace(
            RoseTreeZipper.toTree(contents)
                |> Functor.map(
                    tuple -> {
                        let (_, maybeZipper) = tuple;
                        Option.map(ListZipper.toList, maybeZipper)
                            |> Option.getWithDefault(Nil)
                    }
                )
        )
    }

    ///
    /// Returns the current DrawAtom. If the zipper is aiming at a
    /// `Down`, it will chase until it finds a `Right`
    ///
    pub def focus(zipper: TraceZipper): Option[DrawAtom] = {
        match chaseToNextAtom(zipper) {
            case None => None
            case Some(newZipper) => {
                let TraceZipper(contents) = newZipper;
                let (_, maybeListZipper) = RoseTreeZipper.value(contents);
                match maybeListZipper {
                    case None => None
                    case Some(listZipper) => {
                        let traceEntry = ListZipper.get(listZipper);
                        match traceEntry {
                            // chaseToNextAtom above guarantees that if we're pointing
                            // at something, then that thing is a `Right`. A `Down`
                            // here would indicate a bug.
                            case Down        => unreachable!()
                            case Right(atom) => Some(atom)
                        }
                    }
                }
            }
        }
    }

    pub def replace(zipper: TraceZipper, atom: DrawAtom): Option[TraceZipper] = {
        match chaseToNextAtom(zipper) {
            case None => None
            case Some(normalized) => {
                let TraceZipper(contents) = normalized;
                let newContents =
                    RoseTreeZipper.update(
                        root -> {
                            let (index, maybeListZipper) = root;
                            let newListZipper =
                                Option.map(
                                    listZipper -> ListZipper.replace(listZipper, Right(atom)),
                                    maybeListZipper
                                );
                            (index, newListZipper)
                        },
                        contents
                    );
                Some(TraceZipper(newContents))
            }
        }
    }
}
