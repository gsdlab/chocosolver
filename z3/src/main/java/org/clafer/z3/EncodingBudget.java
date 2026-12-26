package org.clafer.z3;

/** Cooperative construction deadline; nested builds restore their caller's budget. */
final class EncodingBudget implements AutoCloseable {
    private static final ThreadLocal<Long> DEADLINE = new ThreadLocal<>();
    private final Long previous = DEADLINE.get();
    private EncodingBudget(int millis) {
        Long requested = millis == 0 ? null : System.nanoTime() + millis * 1_000_000L;
        if (previous == null) DEADLINE.set(requested);
        else if (requested != null) DEADLINE.set(requested - previous < 0 ? requested : previous);
    }
    static EncodingBudget start(int millis) { return new EncodingBudget(millis); }
    static long remainingMillis() {
        Long deadline = DEADLINE.get();
        if (deadline == null) return Long.MAX_VALUE;
        long remainingNanos = deadline - System.nanoTime();
        return remainingNanos <= 0 ? 0L : remainingNanos / 1_000_000L;
    }
    static void check() {
        Long deadline = DEADLINE.get();
        if (deadline != null && System.nanoTime() - deadline >= 0)
            throw new Z3Backend.Inconclusive("encoding timeout reached before solver search");
        if (Thread.currentThread().isInterrupted()) throw new Z3Backend.Inconclusive("encoding interrupted");
    }
    @Override public void close() { if (previous == null) DEADLINE.remove(); else DEADLINE.set(previous); }
}
