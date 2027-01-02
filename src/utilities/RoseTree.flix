pub mod RoseTree {
    use Util.Json.JsonError
    use Util.Json.FromJson
    use Util.Json
    use Util.Json.ToJson
    use RoseTree.kMapTree
    use RoseTree.kMapList
    pub enum RoseTree[a] with Eq, Order, ToString {
        case RoseTree(a, List[RoseTree[a]])
    }

    instance Functor[RoseTree] {
        pub def map(
            f: a -> b \ ef,
            x: RoseTree[a]
        ): RoseTree[b] \ ef = RoseTree.kMapTree(f, x, y -> y)
    }

    instance Foldable[RoseTree] {
        pub def foldLeft(
            f: b -> (a -> b \ ef),
            s: b,
            t: RoseTree[a]
        ): b \ ef = List.foldLeft(f, s, flattenBreadthFirst(t))

        pub def foldRight(
            f: a -> (b -> b \ ef),
            s: b,
            t: RoseTree[a]
        ): b \ ef = List.foldRight(f, s, flattenBreadthFirst(t))
    }

    pub def root(tree: RoseTree[a]): a = {
        let RoseTree(root, _) = tree;
        root
    }

    pub def children(tree: RoseTree[a]): List[RoseTree[a]] = {
        let RoseTree(_, children) = tree;
        children
    }

    def kMapList(
        f: a -> b \ ef,
        list: List[RoseTree[a]],
        k: List[RoseTree[b]] -> c \ ef
    ): c \ ef = {
        match list {
            case Nil => k(Nil)
            case head :: tail => kMapTree(
                f,
                head,
                newHead -> kMapList(f, tail, newTail -> k(newHead :: newTail))
            )
        }
    }

    def kMapTree(
        f: a -> b \ ef,
        x: RoseTree[a],
        k: RoseTree[b] -> c \ ef
    ): c \ ef = {
        let RoseTree(root, children) = x;
        kMapList(f, children, mappedChildren -> k(RoseTree(f(root), mappedChildren)))
    }

/*
    pub def recurMapList(f: a -> b, list: List[RoseTree[a]]): List[RoseTree[b]] = {
        match list {
            case Nil => Nil
            case head :: tail => recurMapTree(f, head) :: recurMapList(f, tail)
        }
    }

    pub def recurMapTree(f: a -> b, x: RoseTree[a]): RoseTree[b] = {
            let RoseTree(root, children) = x;
            RoseTree(f(root), recurMapList(f, children))
    }
    */

    ///
    /// Not stack safe
    ///
    def _mapUnsafe(f: a -> b \ ef, x: RoseTree[a]): RoseTree[b] \ ef = {
        let RoseTree(root, children) = x;
        RoseTree(f(root), List.map(RoseTree._mapUnsafe(f), children))
    }

    pub def flattenBreadthFirst(x: RoseTree[a]): List[a] = {
        region rc {
            let queue = MutDeque.empty(rc);

            def recursive(result: List[a]): List[a] = {
                let head = MutDeque.popFront(queue);
                match head {
                    case Some(current) => {
                        let RoseTree(root, children) = current;
                        MutDeque.pushBackAll(children, queue);
                        recursive(root :: result)
                    }
                    case None => result
                }
            };

            MutDeque.pushFront(x, queue);
            List.reverse(recursive(Nil))
        }
    }

    def subtreesList(
        trees: List[RoseTree[a]],
        acc: List[RoseTree[a]]
    ): List[RoseTree[a]] = {
        match trees {
            case Nil          => Nil
            case head :: tail => subtreesList(tail, RoseTree.subtreesTree(head, acc))
        }
    }

    def subtreesTree(tree: RoseTree[a], acc: List[RoseTree[a]]): List[RoseTree[a]] = {
        let RoseTree(_, children) = tree;
        RoseTree.subtreesList(children, tree :: acc)
    }

    def kSubtreesList(
        trees: List[RoseTree[a]],
        acc: List[RoseTree[a]],
        k: List[RoseTree[a]] -> r
    ): r = {
        match trees {
            case Nil => k(acc)
            case head :: tail => RoseTree.kSubtreesTree(
                head,
                acc,
                treeResult ->
                    kSubtreesList(tail, treeResult, k)
            )
        }
    }

    def kSubtreesTree(
        tree: RoseTree[a],
        acc: List[RoseTree[a]],
        k: (List[RoseTree[a]]) -> r
    ): r = {
        let RoseTree(_, children) = tree;
        RoseTree.kSubtreesList(children, tree :: acc, k)
    }

    pub def subtrees(tree: RoseTree[a]): List[RoseTree[a]] = {
        let allSubtrees = RoseTree.kSubtreesTree(tree, Nil, x -> List.reverse(x));
        match allSubtrees {
            case Nil                     => Nil // impossible
            case Cons(_, properSubtrees) => properSubtrees
        }
    }

    instance ToJson[RoseTree[a]] with ToJson[a] {
        pub def toJson(x: RoseTree[a]): Json = Slugs.roseTreeToJsonSlug(x)
    }

    instance FromJson[RoseTree[a]] with FromJson[a] {
        pub def fromJson(j: Json): Result[JsonError, RoseTree[a]] = Slugs.roseTreeFromJsonSlug(j)
    }
}
