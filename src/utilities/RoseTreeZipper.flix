pub mod RoseTreeZipper {
    use RoseTreeZipper.Breadcrumb.Breadcrumb
    use RoseTreeZipper.RoseTreeZipper
    pub enum RoseTreeZipper[a](
        List[Breadcrumb[a]],
        List[RoseTree[a]],
        RoseTree[a],
        List[RoseTree[a]]
    )

    pub enum Breadcrumb[a](
        List[RoseTree[a]],
        a,
        List[RoseTree[a]]
    )

    pub def fromTree(tree: RoseTree[a]): RoseTreeZipper[a] = {
        RoseTreeZipper(Nil, Nil, tree, Nil)
    }

    pub def value(zipper: RoseTreeZipper[a]): a = {
        let RoseTreeZipper(_, _, RoseTree(x, _), _) = zipper;
        x
    }

    pub def children(zipper: RoseTreeZipper[a]): List[RoseTree[a]] = {
        let RoseTreeZipper(_, _, RoseTree(_, children), _) = zipper;
        children
    }

    pub def right(zipper: RoseTreeZipper[a]): Option[RoseTreeZipper[a]] = {
        let RoseTreeZipper(parents, leftSiblings, focus, rightSiblings) = zipper;
        match rightSiblings {
            case Nil => None
            case head :: tail => Some(
                RoseTreeZipper(
                    parents,
                    focus :: leftSiblings,
                    head,
                    tail
                )
            )
        }
    }

    pub def left(zipper: RoseTreeZipper[a]): Option[RoseTreeZipper[a]] = {
        let RoseTreeZipper(parents, leftSiblings, focus, rightSiblings) = zipper;
        match leftSiblings {
            case Nil => None
            case head :: tail => Some(
                RoseTreeZipper(
                    parents,
                    tail,
                    head,
                    focus :: rightSiblings
                )
            )
        }
    }

    pub def leftmost(zipper: RoseTreeZipper[a]): RoseTreeZipper[a] = {
        match RoseTreeZipper.left(zipper) {
            case None    => zipper
            case Some(z) => leftmost(z)
        }
    }

    pub def leftmostChild(zipper: RoseTreeZipper[a]): Option[RoseTreeZipper[a]] = {
        let RoseTreeZipper(
            parents,
            leftSiblings,
            RoseTree(focus, children),
            rightSiblings
        ) = zipper;

        match children {
            case Nil => None
            case head :: tail => Some(
                RoseTreeZipper(
                    Breadcrumb(leftSiblings, focus, rightSiblings) :: parents,
                    Nil,
                    head,
                    tail
                )
            )
        }
    }

    pub def rightN(zipper: RoseTreeZipper[a], i: Int32): Option[RoseTreeZipper[a]] = {
        if (i <= 0)
            Some(zipper)
        else {
            let RoseTreeZipper(parents, leftSiblings, focus, rightSiblings) = zipper;
            match rightSiblings {
                case Nil => None
                case head :: tail => rightN(
                    RoseTreeZipper(parents, focus :: leftSiblings, head, tail),
                    i - 1
                )
            }
        }
    }

    pub def nthChild(zipper: RoseTreeZipper[a], i: Int32): Option[RoseTreeZipper[a]] = {
        match RoseTreeZipper.leftmostChild(zipper) {
            case None        => None
            case Some(child) => RoseTreeZipper.rightN(child, i)
        }
    }

    pub def nthChildTree(zipper: RoseTreeZipper[a], i: Int32): Option[RoseTree[a]] = {
        match nthChild(zipper, i) {
            case None                                => None
            case Some(RoseTreeZipper(_, _, tree, _)) => Some(tree)
        }
    }

    pub def up(zipper: RoseTreeZipper[a]): Option[RoseTreeZipper[a]] = {
        let RoseTreeZipper(
            parents,
            _,
            _,
            _
        ) = zipper;
        match parents {
            case Nil => None
            case Breadcrumb(newLeftSiblings, newFocus, newRightSiblings) :: ancestors => {
                let RoseTreeZipper(_, _, oldFocus, oldRightSiblings) = RoseTreeZipper.leftmost(zipper);
                Some(
                    RoseTreeZipper(
                        ancestors,
                        newLeftSiblings,
                        RoseTree(newFocus, oldFocus :: oldRightSiblings),
                        newRightSiblings
                    )
                )
            }
        }
    }

    pub def update(f: a -> a, zipper: RoseTreeZipper[a]): RoseTreeZipper[a] = {
        let RoseTreeZipper(
            parents,
            leftSiblings,
            RoseTree(root, children),
            rightSiblings
        ) = zipper;
        RoseTreeZipper(
            parents,
            leftSiblings,
            RoseTree(f(root), children),
            rightSiblings
        )
    }

    pub def replaceFocus(zipper: RoseTreeZipper[a], newRoot: a): RoseTreeZipper[a] = {
        let RoseTreeZipper(
            parents,
            leftSiblings,
            RoseTree(_, children),
            rightSiblings
        ) = zipper;
        RoseTreeZipper(
            parents,
            leftSiblings,
            RoseTree(newRoot, children),
            rightSiblings
        )
    }

    pub def replaceCurrentSubtree(
        zipper: RoseTreeZipper[a],
        tree: RoseTree[a]
    ): RoseTreeZipper[a] = {
        let RoseTreeZipper(parents, leftSiblings, _, rightSiblings) = zipper;
        RoseTreeZipper(parents, leftSiblings, tree, rightSiblings)
    }

    pub def isRoot(zipper: RoseTreeZipper[a]): Bool = {
        let RoseTreeZipper(parents, _, _, _) = zipper;
        match parents {
            case Nil => true
            case _   => false
        }
    }

    pub def toTree(zipper: RoseTreeZipper[a]): RoseTree[a] = {
        let goneUp = up(zipper);
        match goneUp {
            case None => {
                let RoseTreeZipper(_, _, focus, _) = zipper;
                focus
            }
            case Some(newZipper) => toTree(newZipper)
        }
    }

    pub def getPath(zipper: RoseTreeZipper[a]): List[Int32] = {
        def recursive(z: RoseTreeZipper[a], acc: List[Int32]): List[Int32] = {
            match up(z) {
                case None => acc
                case Some(above) => {
                    let RoseTreeZipper(_, leftSiblings, _, _) = above;
                    recursive(
                        above,
                        List.length(leftSiblings) :: acc
                    )
                }
            }
        };
        recursive(zipper, Nil)
    }

    pub def childZippers(zipper: RoseTreeZipper[a]): List[RoseTreeZipper[a]] = {
        def recursive(
            child: Option[RoseTreeZipper[a]],
            acc: List[RoseTreeZipper[a]]
        ): List[RoseTreeZipper[a]] = {
            match child {
                case None    => acc
                case Some(x) => recursive(right(x), x :: acc)
            }
        };

        recursive(leftmostChild(zipper), Nil)
    }

    pub def getContexts(zipper: RoseTreeZipper[a]): List[RoseTreeZipper[a]] = {
        def recursive(
            acc: List[RoseTreeZipper[a]],
            stack: List[RoseTreeZipper[a]]
        ): List[RoseTreeZipper[a]] = match stack {
            case Nil => List.reverse(acc)
            case Cons(current, tail) => {
                let newAcc = current :: acc;
                let newStack = List.append(
                    childZippers(current),
                    tail
                );
                recursive(newAcc, newStack)
            }
        };
        recursive(Nil, zipper :: Nil)
    }

    pub def focus(zipper: RoseTreeZipper[a]): RoseTree[a] = {
        let RoseTreeZipper(_, _, subtree, _) = zipper;
        subtree
    }
}
