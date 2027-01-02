///
/// A type for lazy streams.
///
pub mod Stream {
    use SemiGroup.combine
    use Stream.StreamEntry.Item
    use Stream.StreamEntry.Nil
    pub enum Stream[a: Type](Unit -> StreamEntry[a])

    enum StreamEntry[a: Type] {
        case Nil,
        case Item(a, Stream[a])
    }

    instance SemiGroup[Stream[a]] {
        pub def combine(x: Stream[a], y: Stream[a]): Stream[a] = combine(x, y)
    }

    instance Monoid[Stream[a]] {
        pub def empty(_unit: Unit): Stream[a] = empty()
    }

    def mapEntry(f: a -> b, x: StreamEntry[a]): StreamEntry[b] = match x {
        case Nil           => Nil
        case Item(a, next) => Item(f(a), map(f, next))
    }

    pub def map(f: a -> b, x: Stream[a]): Stream[b] = {
        let Stream(streamFn) = x;
        Stream(() -> mapEntry(f, streamFn()))
    }

    pub def flatMap(
        f: a -> Stream[b],
        x: Stream[a]
    ): Stream[b] = {
        match invoke(x) {
            case Nil => Stream(() -> Nil)
            case Item(a, next) => {
                let first = f(a);
                let rest = flatMap(f, next);
                combine(first, rest)
            }
        }
    }

    pub def empty(): Stream[a] = Stream(() -> Nil)

    pub def of(x: a): Stream[a] = Stream(() -> Item(x, Stream(() -> Nil)))

    pub def fromList(l: List[a]): Stream[a] = match l {
        case List.Nil         => Stream(() -> Nil)
        case List.Cons(x, xs) => Stream(() -> Item(x, fromList(xs)))
    }

    pub def filter(f: a -> Bool, x: Stream[a]): Stream[a] = {
        Stream(
            () -> match invoke(x) {
                case Nil => Nil
                case Item(a, next) => if (f(a))
                    Item(a, next)
                else
                    invoke(filter(f, next))
            }
        )
    }

    pub def filterMap(
        f: a -> Option[b],
        x: Stream[a]
    ): Stream[b] = {
        flatMap(
            item -> {
                let mapped = f(item);
                match mapped {
                    case None    => Stream.empty()
                    case Some(y) => Stream.of(y)
                }
            },
            x
        )
    }

    pub def combine(x: Stream[a], y: Stream[a]): Stream[a] = {
        Stream(
            () -> match invoke(x) {
                case Nil           => invoke(y)
                case Item(a, next) => Item(a, combine(next, y))
            }
        )
    }

    def invoke(x: Stream[a]): StreamEntry[a] = {
        let Stream(fn) = x;
        fn()
    }

    pub def take(n: Int32, x: Stream[a]): Stream[a] = {
        Stream(
            () ->
                if (n <= 0)
                    Nil
                else
                    match invoke(x) {
                        case Nil           => Nil
                        case Item(a, next) => Item(a, take(n - 1, next))
                    }
        )
    }

    pub def takeWhile(f: a -> Bool, x: Stream[a]): Stream[a] = {
        Stream(
            () -> match invoke(x) {
                case Nil           => Nil
                case Item(a, next) => if (f(a)) Item(a, takeWhile(f, next)) else Nil
            }
        )
    }

    pub def first(x: Stream[a]): Option[a] = match invoke(x) {
        case Nil        => None
        case Item(a, _) => Some(a)
    }

    pub def iterate(
        initial: a,
        condition: a -> Bool,
        update: a -> a
    ): Stream[a] = {
        if (condition(initial))
            Stream.empty()
        else
            Stream(() -> Item(initial, iterate(update(initial), condition, update)))
    }
}
