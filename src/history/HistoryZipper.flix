pub mod HistoryZipper {
    pub enum HistoryZipper(
        List[HistoryZipper],
        Option[ListZipper[DrawAtom]],
        Option[ListZipper[RoseTree[List[DrawAtom]]]]
    )

    pub def fromTree(tree: RoseTree[List[DrawAtom]]): HistoryZipper = {
        let RoseTree(root, children) = tree;
        HistoryZipper(Nil, ListZipper.fromList(root), ListZipper.fromList(children))
    }

    pub def next(zipper: HistoryZipper): Option[(HistoryZipper, DrawAtom)] = {
        let HistoryZipper(parents, currentItems, childItems) = zipper;
        match currentItems {
            case None => None
            case Some(listZipper) => {
                let value = ListZipper.get(listZipper);
                let moved = ListZipper.right(listZipper);
                Some((HistoryZipper(parents, moved, childItems), value))
            }
        }
    }

    pub def down(zipper: HistoryZipper): Option[HistoryZipper] = {
        let HistoryZipper(parents, _, childItems) = zipper;
        match childItems {
            case None => None
            case Some(childZipper) => {
                let focus = ListZipper.get(childZipper);
                let newItems = ListZipper.fromList(
                    RoseTree.root(focus)
                );
                let newChildren = RoseTree.children(focus);
                Some(
                    HistoryZipper(
                        zipper :: parents,
                        newItems,
                        ListZipper.fromList(newChildren)
                    )
                )
            }
        }
    }

    pub def up(zipper: HistoryZipper): Option[HistoryZipper] = {
        let HistoryZipper(parents, _, _) = zipper;
        match parents {
            case Nil         => None
            case parent :: _ => Some(parent)
        }
    }
}
