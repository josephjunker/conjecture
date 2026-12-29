pub mod DrawAtom {
    use Util.Json
    use Util.Json.ToJson
    use Util.Json.FromJson
    use Util.Json.JsonError

    pub enum DrawAtom with Eq, Order, ToString {
        case Trivial1,
        case Trivial2,
        case Regular(Int64, Sign, Simplify),
        case Edge(Int64, Sign)
    }

    pub enum Sign with Eq, Order, ToString {
        case Positive,
        case Negative
    }

    pub enum Simplify with Eq, Order, ToString {
        case Yes,
        case No
    }

    instance ToJson[Sign] {
        pub def toJson(x: Sign): Json = Slugs.signToJsonSlug(x)
    }

    instance FromJson[Sign] {
        pub def fromJson(j: Json): Result[JsonError, Sign] = Slugs.signFromJsonSlug(j)
    }

    instance ToJson[Simplify] {
        pub def toJson(x: Simplify): Json = Slugs.simplifyToJsonSlug(x)
    }

    instance FromJson[Simplify] {
        pub def fromJson(j: Json): Result[JsonError, Simplify] = Slugs.simplifyFromJsonSlug(j)
    }

    instance ToJson[DrawAtom] {
        pub def toJson(x: DrawAtom): Json = Slugs.drawAtomToJsonSlug(x)
    }

    instance FromJson[DrawAtom] {
        pub def fromJson(j: Json): Result[JsonError, DrawAtom] = Slugs.drawAtomFromJsonSlug(j)
    }
}
