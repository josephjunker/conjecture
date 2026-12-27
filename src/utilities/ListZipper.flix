pub mod ListZipper {
    use ListZipper.leftmost
    use ListZipper.Zipper
    pub enum ListZipper[a] with Eq, Order, ToString {
        case Zipper(List[a], a, List[a])
    }

    pub def fromNeList(list: Nel[a]): ListZipper[a] = {
        let Nel(head, tail) = list;
        Zipper(Nil, head, tail)
    }

    pub def fromList(list: List[a]): Option[ListZipper[a]] = {
        match list {
            case head :: tail => Some(Zipper(Nil, head, tail))
            case _            => None
        }
    }

    pub def get(zipper: ListZipper[a]): a = {
        let Zipper(_, value, _) = zipper;
        value
    }

    pub def left(zipper: ListZipper[a]): Option[ListZipper[a]] = {
        match zipper {
            case Zipper(head :: tail, focus, right) => Some(Zipper(tail, head, focus :: right))
            case _                                  => None
        }
    }

    pub def right(zipper: ListZipper[a]): Option[ListZipper[a]] = {
        match zipper {
            case Zipper(left, focus, head :: tail) => Some(Zipper(focus :: left, head, tail))
            case _                                 => None
        }
    }

    pub def replace(zipper: ListZipper[a], newFocus: a): ListZipper[a] = {
        let Zipper(left, _, right) = zipper;
        Zipper(left, newFocus, right)
    }

    pub def leftmost(zipper: ListZipper[a]): ListZipper[a] = {
        match zipper {
            case Zipper(head :: tail, focus, right) => leftmost(Zipper(tail, head, focus :: right))
            case _                                  => zipper
        }
    }

    pub def rightmost(zipper: ListZipper[a]): ListZipper[a] = {
        match zipper {
            case Zipper(left, focus, head :: tail) => rightmost(Zipper(focus :: left, head, tail))
            case _                                 => zipper
        }
    }

    pub def toNeList(zipper: ListZipper[a]): Nel[a] = {
        let Zipper(_, focus, tail) = leftmost(zipper);
        Nel(focus, tail)
    }

    pub def toList(zipper: ListZipper[a]): List[a] = {
        let Zipper(_, focus, tail) = leftmost(zipper);
        focus :: tail
    }
}
