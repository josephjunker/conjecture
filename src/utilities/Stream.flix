///
/// A type for lazy streams.
/// Kind of silly to do this in a language with effects,
/// rather than just define an Iterable effect, but I haven't
/// figured out how to properly do that yet.
///
pub mod Stream {
    use Stream.concat
    use Stream.StreamEntry.Item
    use Stream.StreamEntry.Nil
    pub enum Stream[a: Type, ef: Eff](Unit -> StreamEntry[a, ef] \ ef)

    enum StreamEntry[a: Type, ef: Eff] {
        case Nil,
        case Item(a, Stream[a, ef])
    }

    instance SemiGroup[Stream[a, ef]] {
        pub def combine(x: Stream[a, ef], y: Stream[a, ef]): Stream[a, ef] = concat(x, y)
    }

    instance Monoid[Stream[a, ef]] {
        pub def empty(_unit: Unit): Stream[a, ef] = empty()
    }

    def mapEntry(f: a -> b \ ef0, x: StreamEntry[a, ef1]): StreamEntry[b, { ef0, ef1 }] \ ef0 = match x {
        case Nil           => Nil
        case Item(a, next) => Item(f(a), map(f, next))
    }

    pub def map(f: a -> b \ ef0, x: Stream[a, ef1]): Stream[b, { ef0, ef1 }] = {
        let Stream(streamFn) = x;
        Stream(() -> mapEntry(f, streamFn()))
    }

    pub def flatMap(
        f: a -> Stream[b, { ef0, ef1, ef2 }] \ ef0,
        x: Stream[a, { ef0, ef1, ef2 }]
    ): Stream[b, { ef0, ef1, ef2 }] \ { ef0, ef1, ef2 } = {
        match invoke(x) {
            case Nil => Stream(() -> Nil)
            case Item(a, next) => {
                let first = f(a);
                let tail = Stream(
                    () -> {
                        let Stream(thunk) = flatMap(f, next);
                        thunk()
                    }
                );
                concat(first, tail)
            }
        }
    }

    pub def empty(): Stream[a, _ef] = Stream(() -> Nil)

    pub def of(x: a): Stream[a, _ef] = Stream(() -> Item(x, Stream(() -> Nil)))

    pub def fromList(l: List[a]): Stream[a, {}] = match l {
        case List.Nil         => Stream(() -> Nil)
        case List.Cons(x, xs) => Stream(() -> Item(x, fromList(xs)))
    }

    pub def filter(f: a -> Bool, x: Stream[a, ef]): Stream[a, ef] = {
        Stream(
            () -> match invoke(x) {
                case Nil => Nil
                case Item(a, next) => if (f(a))
                    Item(a, filter(f, next))
                else
                    invoke(filter(f, next))
            }
        )
    }

    pub def filterMap(
        f: a -> Option[b] \ ef0,
        x: Stream[a, { ef0, ef1 }]
    ): Stream[b, { ef0, ef1 }] \ { ef0, ef1 } = {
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

    pub def concat(x: Stream[a, ef], y: Stream[a, ef]): Stream[a, ef] = {
        Stream(
            () -> match invoke(x) {
                case Nil           => invoke(y)
                case Item(a, next) => Item(a, concat(next, y))
            }
        )
    }

    def invoke(x: Stream[a, ef]): StreamEntry[a, ef] \ ef = {
        let Stream(fn) = x;
        fn()
    }

    pub def take(n: Int32, x: Stream[a, ef]): Stream[a, ef] = {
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

    pub def takeWhile(f: a -> Bool \ ef0, x: Stream[a, ef1]): Stream[a, { ef0, ef1 }] = {
        Stream(
            () -> match invoke(x) {
                case Nil           => Nil
                case Item(a, next) => if (f(a)) Item(a, takeWhile(f, next)) else Nil
            }
        )
    }

    pub def first(x: Stream[a, ef1]): Option[a] \ ef1 = match invoke(x) {
        case Nil        => None
        case Item(a, _) => Some(a)
    }

    pub def iterate(
        initial: a,
        continueWhile: a -> Bool \ { ef0, ef1 },
        update: a -> a \ { ef0, ef1 }
    ): Stream[a, { ef0, ef1 }] \ { ef0, ef1 } = {
        if (not continueWhile(initial))
            Stream.empty()
        else
            Stream(() -> Item(initial, iterate(update(initial), continueWhile, update)))
    }
}
