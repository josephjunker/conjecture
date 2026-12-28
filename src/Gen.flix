pub mod Gen {
    use Math.Random

    pub eff Gen {
        def getBool(): Bool
        def getBoolWith(f: BoolGen -> BoolGen): Bool
        def getInt64(): Int64
        def getInt64With(f: IntGen64 -> IntGen64): Int64
        def getFloat64(): Float64
        def getFloat64With(f: FloatGen64 -> FloatGen64): Float64

        ///
        /// Do not call this; everything will break
        ///
        def z_do_not_use_ascend(): Unit

        ///
        /// Do not call this; everything will break
        ///
        def z_do_not_use_descend(): Unit
    }

    ///
    /// Call a child generator. You should almost always prefer this over
    /// manually calling multiple compound generation functions in a row.
    ///
    pub def call(gen: CompoundGen[a]): a \ Gen = {
        let CompoundGen(innerGen) = gen;
        z_do_not_use_descend();
        let result = innerGen();
        z_do_not_use_ascend();
        result
    }
}
