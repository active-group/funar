public sealed interface Animal {
    Animal runOver2();

    record Dillo(boolean isAlive, int weight) implements Animal {
        @Override
        public Animal runOver2() {
            return new Dillo(false, this.weight);
        }
    }
    record Parrot(String sentence, int weight) implements Animal {
        @Override
        public Animal runOver2() {
            return new Parrot("", this.weight);
        }
    }
    default Animal runOver() {
        return switch (this) {
            case Dillo(var isAlive, var weight) ->
                    new Dillo(false, weight);
            case Parrot(var sentence, var weight) ->
                    new Parrot("", weight);
        };
    }
}
