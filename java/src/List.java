public sealed interface List<A> {
    record Empty<A>() implements List<A> {}
    record Cons<A>(A first, List<A> rest) implements List<A> {}

}
