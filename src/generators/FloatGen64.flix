pub mod FloatGen64 {
    use Fs.Size
    use FloatGen64.allowInfinity
    use Chain.One
    use DrawAtom.{Trivial1, Trivial2, Regular, Edge, Sign, Simplify}
    use DrawAtom.Sign.Positive
    use DrawAtom.Simplify.Yes

    import java.lang.Double

    pub enum FloatGen64({
        min              = Float64,
        max              = Float64,
        shrinkingTowards = Float64,
        allowInfinity    = Bool,
        allowNaN         = Bool
    })

    pub def basic(): FloatGen64 = FloatGen64({
        min              = Float64.minValue(),
        max              = Float64.maxValue(),
        shrinkingTowards = 0f64,
        allowInfinity    = true,
        allowNaN         = true
    })

    pub def boring(): FloatGen64 = FloatGen64({
        min              = Float64.minValue(),
        max              = Float64.maxValue(),
        shrinkingTowards = 0f64,
        allowInfinity    = false,
        allowNaN         = false
    })

    pub def withMin(min: Float64, gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({min = min | opts})
    }

    pub def withMax(max: Float64, gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({max = max | opts})
    }

    pub def shrinkTowards(target: Float64, gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({shrinkingTowards = target | opts})
    }

    pub def allowInfinity(gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({allowInfinity = true | opts})
    }

    pub def disallowInfinity(gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({allowInfinity = false | opts})
    }

    pub def allowNaN(gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({allowNaN = true | opts})
    }

    pub def disallowNaN(gen: FloatGen64): FloatGen64 = {
        let FloatGen64(opts) = gen;
        FloatGen64({allowNaN = false | opts})
    }

    pub def produce(gen: FloatGen64, atom1: DrawAtom, atom2: DrawAtom): Float64 = {
        let FloatGen64({min, max, shrinkingTowards, allowInfinity, allowNaN}) = gen;
        let result = match atom1 {
            case Trivial1 => shrinkingTowards
            case Trivial2 => shrinkingTowards
            case Regular(magnitude, sign, simplify) => {
                let generated = generateFromSecondAtom(
                    gen,
                    magnitude,
                    atom2,
                    sign
                );
                if (simplify == Simplify.Yes)
                    Int64.toFloat64(
                        Float64.clampToInt64(
                            min = Int64.minValue(),
                            max = Int64.maxValue(),
                            nanValue = 0i64,
                            generated
                        )
                    )
                else
                    generated
            }
            case Edge(magnitude, sign) =>
                match matchMagnitude(magnitude) {
                    case SizeCase.One =>
                        if (sign == Positive) 0f64 else -0f64
                    case SizeCase.Two => {
                        if (sign == Positive)
                            Float64.minPositiveValue()
                        else
                            -Float64.minPositiveValue()
                    }
                    case SizeCase.Three =>
                        if (sign == Positive) Float64.maxValue() else -Float64.maxValue()
                    case SizeCase.Four => {
                        if (not allowInfinity) {
                            generateFromSecondAtom(
                                gen,
                                magnitude,
                                atom2,
                                sign
                            )
                        } else {
                            if (sign == Positive)
                                Float64.positiveInfinity()
                            else
                                Float64.negativeInfinity()
                        }
                    }
                    case SizeCase.Five => {
                        if (allowNaN)
                            Float64.nan()
                        else {
                            if (sign == Positive)
                                Float64.positiveInfinity()
                            else
                                Float64.negativeInfinity()
                        }
                    }
                }
        };
        if (result < min) min else Float64.max(result, max)
    }

    def generateFromSecondAtom(
        gen: FloatGen64,
        firstMagnitude: Int64,
        secondAtom: DrawAtom,
        sign: Sign
    ): Float64 = {
        let FloatGen64(genOpts) = gen;
        let shrinkingTowards = genOpts#shrinkingTowards;
        let allowNaN = genOpts#allowNaN;
        let allowInfinity = genOpts#allowInfinity;
        match secondAtom {
            case Trivial1 => 0f64
            case Trivial2 => 1f64
            case Regular(magnitude, _, _) =>
                generateFromMagnitudes(
                    gen,
                    firstMagnitude,
                    magnitude,
                    sign
                )
            case Edge(secondMagnitude, _) => {
                match matchMagnitude(secondMagnitude) {
                    case SizeCase.One => if (sign == Positive) 0f64 else -0f64
                    case SizeCase.Two => {
                        if (sign == Positive)
                            Float64.minPositiveValue()
                        else
                            -Float64.minPositiveValue()
                    }
                    case SizeCase.Three => {
                        if (sign == Positive)
                            shrinkingTowards + 1f64
                        else
                            shrinkingTowards - 1f64
                    }
                    case SizeCase.Four => {
                        if (not allowInfinity)
                            generateFromMagnitudes(
                                gen,
                                firstMagnitude,
                                secondMagnitude,
                                sign
                            )
                        else if (sign == Positive)
                            Float64.positiveInfinity()
                        else
                            Float64.negativeInfinity()
                    }
                    case SizeCase.Five => {
                        if (allowNaN)
                            Float64.nan()
                        else if (allowInfinity)
                            Float64.positiveInfinity()
                        else
                            generateFromMagnitudes(
                                gen,
                                firstMagnitude,
                                secondMagnitude,
                                sign
                            )
                    }
                }
            }
        }
    }

    def generateFromMagnitudes(
        gen: FloatGen64,
        firstMagnitude: Int64,
        secondMagnitude: Int64,
        sign: Sign
    ): Float64 = {
        let FloatGen64(opts) = gen;
        let min = opts#min;
        let max = opts#max;
        let negative = if (max <= 0f64) true else if (min > 0f64) false else sign == Positive;
        let signInt = signToFloat64Bits(negative);
        let mantissa = magnitudeToMantissa(firstMagnitude);
        let exponent = magnitudeToExponent(secondMagnitude);
        rawBitsToFloat64(signInt, mantissa, exponent)
    }

    def rawBitsToFloat64(
        signBits: Int64,
        mantissaBits: Int64,
        exponentBits: Int64
    ): Float64 = {
        let bits = Int64.bitwiseOr(signBits, Int64.bitwiseOr(mantissaBits, exponentBits));
        Double.longBitsToDouble(bits)
    }

    def magnitudeToMantissa(magnitude: Int64): Int64 = {
        Int64.bitwiseAnd(magnitude, 0x000FFFFFFFFFFFFFi64)
    }

    def magnitudeToExponent(magnitude: Int64): Int64 = {
        Int64.leftShift(Int64.bitwiseAnd(magnitude, 0x7FFi64), 52)
    }

    def signToFloat64Bits(sign: Bool): Int64 = Int64.leftShift(if (sign) 1i64 else 0i64, 63)

    def oneFifthMaxInt(): Int64 = Int64.maxValue() / 5i64
    def twoFifthsMaxInt(): Int64 = oneFifthMaxInt() * 2i64
    def threeFifthsMaxInt(): Int64 = oneFifthMaxInt() * 3i64
    def fourFifthsMaxInt(): Int64 = oneFifthMaxInt() * 4i64

    enum SizeCase {
        case One, Two, Three, Four, Five
    }

    def matchMagnitude(magnitude: Int64): SizeCase = {
        if (magnitude < oneFifthMaxInt())
            SizeCase.One
        else if (magnitude < twoFifthsMaxInt())
            SizeCase.Two
        else if (magnitude < threeFifthsMaxInt())
            SizeCase.Three
        else if (magnitude < fourFifthsMaxInt())
            SizeCase.Four
        else
            SizeCase.Five
    }
}
