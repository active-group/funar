public sealed interface Animal {
    record Dillo(boolean isAlive, int weight) implements Animal {}
    record Parrot(String sentence, int weight) implements Animal {}
    default Animal runOver() {
        return switch (this) {
            case Dillo(var isAlive, var weight) ->
                    new Dillo(false, weight);
            case Parrot(var sentence, var weight) ->
                    new Parrot("", weight);
        };
    }
}
