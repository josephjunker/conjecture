def main(): Unit \ IO = {
    println("Hello World!")
}

def _foo(): Int64 \ Gen = {
    Gen.getInt64With(
        IntGen64.min(0i64)
            >> IntGen64.max(10i64)
            >> IntGen64.approaching(5i64)
    )
}
