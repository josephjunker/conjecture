pub mod RoseTree {
    pub enum RoseTree[a] {
        case Tree(a, List[RoseTree[a]])
    }

    instance Functor[RoseTree] {
        pub def map(f: a -> b \ ef, x: RoseTree[a]): RoseTree[b] \ ef = RoseTree.map(f, x)
    }

    instance Foldable[RoseTree] {
        pub def foldLeft(f: b -> (a -> b \ ef), s: b, t: RoseTree[a]): b \ ef = List.foldLeft(f, s, flattenBreadthFirst(t))
        pub def foldRight(f: a -> (b -> b \ ef), s: b, t: RoseTree[a]): b \ ef = List.foldRight(f, s, flattenBreadthFirst(t))
    }

    ///
    /// TODO: Not stack safe
    ///
    pub def map(f: a -> b \ ef, x: RoseTree[a]): RoseTree[b] \ ef = {
        let Tree(root, children) = x;
        Tree(f(root), List.map(RoseTree.map(f), children))
    }

    def flattenBreadthFirst(x: RoseTree[a]): List[a] = {
        region rc {
            let queue = MutDeque.empty(rc);

            def recursive(result: List[a]): List[a] = {
                let head = MutDeque.popFront(queue);
                match head {
                    case Some(current) => {
                        let Tree(root, children) = current;
                        MutDeque.pushBackAll(children, queue);
                        recursive(root :: result)
                    }
                    case None => result
                }
            };

            MutDeque.pushFront(x, queue);
            recursive(Nil)
        }
    }
}
