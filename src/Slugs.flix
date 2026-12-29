pub mod Slugs {
    use Util.Json.ToJson
    use Util.Json.JsonError.DecodeErrorKind.TypeMismatch
    use Util.Json.JsonError.Decode
    use Util.Json.JString
    use Util.Json.JObject
    use Util.Json.JsonError
    use Util.Json.JsonPath
    use Util.Json.JsonPath.JsonStep
    use Util.Json
    use Util.Json.FromJson

    enum SignSlug {
        case Positive,
        case Negative
    }

    pub def signToJsonSlug(x: DrawAtom.Sign): Json = match x {
        case DrawAtom.Sign.Positive => ToJson.toJson(SignSlug.Positive)
        case DrawAtom.Sign.Negative => ToJson.toJson(SignSlug.Negative)
    }

    def slugToSign(x: SignSlug): DrawAtom.Sign = match x {
        case SignSlug.Positive => DrawAtom.Sign.Positive
        case SignSlug.Negative => DrawAtom.Sign.Negative
    }

    pub def signFromJsonSlug(j: Json): Result[JsonError, DrawAtom.Sign] = {
        Functor.map(
            slugToSign,
            FromJson.fromJson(j)
        )
    }

    instance ToJson[SignSlug] {
        pub def toJson(x: SignSlug): Json = match x {
            case SignSlug.Positive => JString("0")
            case SignSlug.Negative => JString("1")
        }
    }

    instance FromJson[SignSlug] {
        pub def fromJson(j: Json): Result[JsonError, SignSlug] = {
            match j {
                case JString("0") => Ok(SignSlug.Positive)
                case JString("1") => Ok(SignSlug.Negative)
                case _ => Err(
                    Decode(JsonPath.empty(), TypeMismatch("Sign"))
                )
            }
        }
    }

    enum SimplifySlug {
        case Yes,
        case No
    }

    pub def simplifyToJsonSlug(x: DrawAtom.Simplify): Json = match x {
        case DrawAtom.Simplify.Yes => ToJson.toJson(SimplifySlug.Yes)
        case DrawAtom.Simplify.No  => ToJson.toJson(SimplifySlug.No)
    }

    def slugToSimplify(x: SimplifySlug): DrawAtom.Simplify = match x {
        case SimplifySlug.Yes => DrawAtom.Simplify.Yes
        case SimplifySlug.No  => DrawAtom.Simplify.No
    }

    pub def simplifyFromJsonSlug(j: Json): Result[JsonError, DrawAtom.Simplify] = {
        Functor.map(
            slugToSimplify,
            FromJson.fromJson(j)
        )
    }

    instance ToJson[SimplifySlug] {
        pub def toJson(x: SimplifySlug): Json = match x {
            case SimplifySlug.Yes => JString("0")
            case SimplifySlug.No  => JString("1")
        }
    }

    instance FromJson[SimplifySlug] {
        pub def fromJson(j: Json): Result[JsonError, SimplifySlug] = {
            match j {
                case JString("0") => Ok(SimplifySlug.Yes)
                case JString("1") => Ok(SimplifySlug.No)
                case _ => Err(
                    Decode(JsonPath.empty(), TypeMismatch("Simplify"))
                )
            }
        }
    }

    enum DrawAtomSlug {
        case Trivial1,
        case Trivial2,
        case Regular(Int64, DrawAtom.Sign, DrawAtom.Simplify),
        case Edge(Int64, DrawAtom.Sign)
    }

    instance ToJson[DrawAtomSlug] {
        pub def toJson(x: DrawAtomSlug): Json = match x {
            case DrawAtomSlug.Trivial1 => JObject(Map#{"t" => JString("t1")})
            case DrawAtomSlug.Trivial2 => JObject(Map#{"t" => JString("t2")})
            case DrawAtomSlug.Regular(magnitude, sign, simplify) => JObject(
                Map#{
                    "t"  => JString("r"),
                    "m"  => ToJson.toJson(magnitude),
                    "s1" => ToJson.toJson(sign),
                    "s2" => ToJson.toJson(simplify)
                }
            )
            case DrawAtomSlug.Edge(magnitude, sign) => JObject(
                Map#{
                    "t" => JString("e"),
                    "m" => ToJson.toJson(magnitude),
                    "s" => ToJson.toJson(sign)
                }
            )
        }
    }

    instance FromJson[DrawAtomSlug] {
        pub def fromJson(j: Json): Result[JsonError, DrawAtomSlug] = {
            forM (
                tag <- FromJson.decodeAtKey("t", j);
                atom <- match tag {
                    case "t1" => Ok(DrawAtomSlug.Trivial1)
                    case "t2" => Ok(DrawAtomSlug.Trivial2)
                    case "r" =>
                        forM (
                            magnitude <- FromJson.decodeAtKey("m", j);
                            sign <- FromJson.decodeAtKey("s1", j);
                            simplify <- FromJson.decodeAtKey("s2", j)
                        ) yield DrawAtomSlug.Regular(magnitude, sign, simplify)
                    case "e" =>
                        forM (
                            magnitude <- FromJson.decodeAtKey("m", j);
                            sign <- FromJson.decodeAtKey("s1", j)
                        ) yield DrawAtomSlug.Edge(magnitude, sign)
                    case _ => Err(
                        Decode(
                            JsonPath.fromList(
                                JsonStep.Key("t") :: Nil
                            ),
                            TypeMismatch("DrawAtom")
                        )
                    )
                }
            ) yield atom
        }
    }

    def drawAtomToSlug(x: DrawAtom): DrawAtomSlug = match x {
        case DrawAtom.Trivial1 => DrawAtomSlug.Trivial1
        case DrawAtom.Trivial2 => DrawAtomSlug.Trivial2
        case DrawAtom.Regular(magnitude, sign, simplify) =>
            DrawAtomSlug.Regular(magnitude, sign, simplify)
        case DrawAtom.Edge(magnitude, sign) => DrawAtomSlug.Edge(magnitude, sign)
    }

    pub def drawAtomToJsonSlug(x: DrawAtom): Json = ToJson.toJson(drawAtomToSlug(x))

    def slugToDrawAtom(x: DrawAtomSlug): DrawAtom = match x {
        case DrawAtomSlug.Trivial1 => DrawAtom.Trivial1
        case DrawAtomSlug.Trivial2 => DrawAtom.Trivial2
        case DrawAtomSlug.Regular(magnitude, sign, simplify) =>
            DrawAtom.Regular(magnitude, sign, simplify)
        case DrawAtomSlug.Edge(magnitude, sign) => DrawAtom.Edge(magnitude, sign)
    }

    pub def drawAtomFromJsonSlug(j: Json): Result[JsonError, DrawAtom] = {
        Functor.map(
            slugToDrawAtom,
            FromJson.fromJson(j)
        )
    }

    ///
    /// Not stack safe, but if the tree is thousands of items deep even after shrinking
    /// then the user was going to have a bad time either way.
    ///
    pub def roseTreeToJsonSlug(x: RoseTree[a]): Json with ToJson[a] = {
        let RoseTree(root, children) = x;
        JObject(Map#{"r" => ToJson.toJson(root), "c" => ToJson.toJson(children)})
    }

    ///
    /// Not stack safe, but if the tree is thousands of items deep even after shrinking
    /// then the user was going to have a bad time either way.
    ///
    pub def roseTreeFromJsonSlug(j: Json): Result[JsonError, RoseTree[a]]
        with FromJson[a] =
        forM (
            root <- FromJson.decodeAtKey("r", j);
            children <- FromJson.decodeAtKey("c", j)
        ) yield RoseTree(root, children)
}
