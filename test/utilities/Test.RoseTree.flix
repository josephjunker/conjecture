mod TestRoseTree {
    use Assert.assertEq
    use RoseTree.RoseTree

    @Test
    def flattenBreadthFirst_small(): Unit \ Assert = {
        let tree = RoseTree(
            1,
            RoseTree(2, Nil) :: RoseTree(3, Nil) :: Nil
        );
        assertEq(expected = 1 :: 2 :: 3 :: Nil, RoseTree.flattenBreadthFirst(tree))
    }

    @Test
    def flattenBreadthFirst_large(): Unit \ Assert = {
        let tree = RoseTree(
            1,
            List#{
                RoseTree(
                    2,
                    List#{RoseTree(4, List#{RoseTree(6, Nil)})}
                ),
                RoseTree(3, List#{RoseTree(5, Nil)})
            }
        );
        assertEq(expected = List#{1, 2, 3, 4, 5, 6}, RoseTree.flattenBreadthFirst(tree))
    }

    @Test
    def map(): Unit \ Assert = {
        let tree = RoseTree(
            1,
            List#{
                RoseTree(
                    2,
                    List#{RoseTree(4, List#{RoseTree(6, Nil)})}
                ),
                RoseTree(3, List#{RoseTree(5, Nil)})
            }
        );
        let expected = RoseTree(
            2,
            List#{
                RoseTree(
                    4,
                    List#{RoseTree(8, List#{RoseTree(12, Nil)})}
                ),
                RoseTree(6, List#{RoseTree(10, Nil)})
            }
        );
        assertEq(expected = expected, Functor.map(x -> x * 2, tree))
    }

    @Test
    def subtrees(): Unit \ Assert = {
        let tree5 = RoseTree(5, Nil);
        let tree4 = RoseTree(4, List#{tree5});
        let tree3 = RoseTree(3, Nil);
        let tree2 = RoseTree(2, List#{tree3, tree4});
        let tree1 = RoseTree(1, List#{tree2});

        let expected = List#{tree1, tree2, tree3, tree4, tree5};

        assertEq({expected = expected}, RoseTree.subtrees(tree1))
    }

    @Test
    def mapIsTailRecursive(): Unit \ Assert = {
        def bigList(depth: Int32, acc: List[RoseTree[Int32]]) = {
            if (depth <= 0) acc else RoseTree(1, Nil) :: acc
        };

        def bigTree(depth: Int32, acc: RoseTree[Int32]) = {
            if (depth <= 0) acc else RoseTree(1, acc :: Nil)
        };

        let huge = bigTree(100_000, RoseTree(1, bigList(100_000, Nil)));

        let RoseTree(root, _children) = Functor.map(x -> x + 1, huge);

        Assert.assertEq(expected = 2, root)
    }
}
