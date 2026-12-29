pub mod History {
    use Util.Json.FromJson
    use Util.Json
    use Util.Json.JsonError
    use Util.Json.ToJson
    use Util.Codec
    pub type alias History = RoseTree[List[DrawAtom]]

    pub def toSlug(history: History): String = {
        let json = ToJson.toJson(history);
        Codec.encodeBase64String(ToString.toString(json))
    }

    pub def fromSlug(string: String): Result[String, History] =
        forM (
            decoded <- Codec.decodeBase64String(string);
            json <- Result.mapErr(ToString.toString, Json.parse(decoded));
            history <- Result.mapErr(ToString.toString, FromJson.fromJson(json))
        ) yield history
}
