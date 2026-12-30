pub mod TraceZipper {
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
}
