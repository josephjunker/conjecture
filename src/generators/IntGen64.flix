pub mod IntGen64 {
    use Foldable.maximum
    use DrawAtom.Sign.Positive
    use DrawAtom.{Trivial1, Trivial2, Regular, Edge, Root}
    pub enum IntGen64({
        min              = Int64,
        max              = Int64,
        shrinkingTowards = Int64
    })

    pub def basic(): IntGen64 = {
        IntGen64({
            min              = Int64.minValue(),
            max              = Int64.maxValue(),
            shrinkingTowards = 0i64
        })
    }

    pub def withMin(min: Int64, gen: IntGen64): IntGen64 = {
        let IntGen64(opts) = gen;
        IntGen64({min = min | opts})
    }

    pub def withMax(max: Int64, gen: IntGen64): IntGen64 = {
        let IntGen64(opts) = gen;
        IntGen64({max = max | opts})
    }

    pub def shrinkTowards(target: Int64, gen: IntGen64): IntGen64 = {
        let IntGen64(opts) = gen;
        IntGen64({shrinkingTowards = target | opts})
    }

    pub def produce(gen: IntGen64, atom: DrawAtom): Int64 = {
        let IntGen64({min, max, shrinkingTowards}) = gen;
        clamp(
            min,
            max,
            match atom {
                case Trivial1 => shrinkingTowards
                case Trivial2 => shrinkingTowards
                case Regular(magnitude, sign, _) => {
                    if (min >= 0i64)
                        min + scale(magnitude, max - min)
                    else if (max <= 0i64)
                        max - scale(magnitude, -(min - max))
                    else if (sign == Positive)
                        scale(magnitude, max)
                    else
                        scale(magnitude, min)
                }
                case Edge(magnitude, sign) => {
                    if (magnitude < oneThirdMax())
                        shrinkingTowards
                    else if (magnitude < twoThirdsMax()) {
                        if (sign == Positive)
                            shrinkingTowards - 1i64
                        else
                            shrinkingTowards
                                + 1i64
                    } else if (sign == Positive)
                        max
                    else
                        min
                }
                case Root => shrinkingTowards
            }
        )
    }

    def oneThirdMax(): Int64 = Int64.maxValue() / 3i64
    def twoThirdsMax(): Int64 = (Int64.maxValue() / 3i64) * 2i64

    def clamp(min: Int64, max: Int64, x: Int64): Int64 = {
        if (x < min) min else if (x > max) max else x
    }

    def scale(magnitude: Int64, range: Int64): Int64 = {
        let ratio = Int64.toFloat64(range) / Int64.toFloat64(Int64.maxValue());
        Float64.clampToInt64(
            min = Int64.minValue(),
            max = Int64.maxValue(),
            nanValue = 0i64,
            Int64.toFloat64(magnitude) * ratio
        )
    }
}
