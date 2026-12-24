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
}
