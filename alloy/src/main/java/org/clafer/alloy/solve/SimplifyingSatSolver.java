package org.clafer.alloy.solve;

import java.util.Arrays;
import java.util.Optional;
import java.util.function.IntSupplier;
import kodkod.engine.satlab.SATAbortedException;
import kodkod.engine.satlab.SATFactory;
import kodkod.engine.satlab.SATSolver;

/**
 * {@link SATSolver} wrapper that performs auxiliary-only 1-occurrence Tseitin
 * variable elimination before handing a CNF to a non-preprocessing SAT solver
 * (such as Alloy 6.2.0's native {@code minisat}, whose JNI binding wraps plain
 * {@code Minisat::Solver} rather than {@code Minisat::SimpSolver}).
 *
 * <p>Variables in {@code 1..primaryVars} are frozen so primary relation variables
 * keep their exact indices and incremental blocking clauses from
 * {@code A4Solution.next()} pass straight through to the warm underlying solver
 * without rebuilding. Only auxiliary Tseitin variables ({@code v > primaryVars})
 * appearing once in either polarity (or purely in one polarity) are eliminated,
 * subject to a bounded resolvent length ({@value #MAX_RESOLVENT_LEN}) and a
 * multi-literal fanout cap ({@value #MAX_MULTI_LIT_FANOUT} when the single-occurrence
 * clause has more than 2 literals), which strictly decreases both variable and
 * clause counts at every elimination step.
 *
 * <p>To keep Java heap usage bounded on very large CNFs (such as tens of millions
 * of clauses that would otherwise stream directly into MiniSat's native memory),
 * buffering switches immediately to direct passthrough streaming into the delegate
 * solver and releases all Java buffers as soon as variable, clause, or literal
 * counts exceed {@link #MAX_VARS_TO_SIMPLIFY}, {@link #MAX_CLAUSES_TO_SIMPLIFY},
 * or {@link #MAX_LITS_TO_SIMPLIFY}. Within those limits, simplification uses a
 * flat primitive clause arena and flat linked-list occurrence pool to avoid
 * per-clause and per-variable object overhead.
 *
 * <p>Eliminated auxiliary variables are reconstructed in exact reverse
 * elimination order via the standard Eén–Biere extension rule so
 * {@link #valueOf(int)} returns a complete, valid model for every variable
 * {@code 1..numberOfVariables()}. If a caller ever adds a post-solve clause
 * mentioning an eliminated variable, the wrapper automatically freezes all
 * variables in that clause and rebuilds the delegate from the raw clauses.
 */
final class SimplifyingSatSolver implements SATSolver {

    static final int MAX_RESOLVENT_LEN = 4;
    static final int MAX_MULTI_LIT_FANOUT = 64;
    static final int MIN_CLAUSES_TO_SIMPLIFY = 64;

    // Bounds keeping SimplifyingSatSolver's peak Java heap well under ~350 MB
    // (safe on default -Xmx4g heaps) while covering models up to several million clauses.
    static final int MAX_VARS_TO_SIMPLIFY = 2_000_000;
    static final int MAX_CLAUSES_TO_SIMPLIFY = 4_000_000;
    static final int MAX_LITS_TO_SIMPLIFY = 12_000_000;
    static final long MAX_TOTAL_RESOLVENTS = 4_000_000L;

    static final class Factory extends SATFactory {

        private static final long serialVersionUID = 1L;
        private final SATFactory base;
        private final transient IntSupplier primaryVarsSupplier;
        private final transient Runnable onCreateSolver;

        Factory(SATFactory base, IntSupplier primaryVarsSupplier) {
            this(base, primaryVarsSupplier, null);
        }

        Factory(SATFactory base, IntSupplier primaryVarsSupplier, Runnable onCreateSolver) {
            if (base.prover()) {
                throw new IllegalArgumentException("SimplifyingSatSolver cannot wrap a SATProver: " + base.id());
            }
            this.base = base;
            this.primaryVarsSupplier = primaryVarsSupplier;
            this.onCreateSolver = onCreateSolver;
        }

        @Override
        public String id() {
            return base.id();
        }

        @Override
        public String type() {
            return base.type();
        }

        @Override
        public String name() {
            return base.name();
        }

        @Override
        public String attributes() {
            return base.attributes();
        }

        @Override
        public Optional<String> getDescription() {
            return base.getDescription();
        }

        @Override
        public boolean prover() {
            return false;
        }

        @Override
        public boolean incremental() {
            return base.incremental();
        }

        @Override
        public boolean isPresent() {
            return base.isPresent();
        }

        // Do not override getLibraries()/getExecutables(): SATFactory.instance() runs
        // init() once per Factory instance, and delegating native library lists would
        // trigger redundant System.load() calls on every solve. Native initialization
        // happens once on the underlying base SATFactory when base.instance() is called.

        @Override
        protected SATSolver createSolver() {
            if (onCreateSolver != null) {
                onCreateSolver.run();
            }
            return new SimplifyingSatSolver(base, primaryVarsSupplier);
        }
    }

    private final SATFactory base;
    private final IntSupplier primaryVarsSupplier;
    private final int maxVarsToSimplify;
    private final int maxClausesToSimplify;
    private final int maxLitsToSimplify;

    private int totalVars;
    private int totalClauses;
    private boolean triviallyUnsat;
    // When true, all Java buffers have been released and calls stream straight to delegate.
    private boolean passthrough;

    // Flat buffer of deduplicated, non-tautological raw clauses for initial simplification
    // and safe fallback if a post-solve clause ever touches an eliminated variable.
    private int[] rawLits = new int[1024];
    private int rawLitsSize;
    private int[] rawOffsets = new int[257];
    private int rawClauseCount;

    // Stamp array used for O(k) clause deduplication, tautology detection, and resolution.
    private int[] litStamp = new int[1];
    private int stamp;

    // Variables forced frozen because a post-solve addClause referenced them after elimination.
    private boolean[] extraFrozen = new boolean[1];

    // Cached frozen primary prefix captured on the first buildAndLoadDelegate(), so a
    // post-solve rebuild cannot observe a mutated primaryVarsSupplier from a later step.
    private int cachedFrozenPrefix = Integer.MIN_VALUE;

    // Active underlying solver state (lazily created on first solve() or passthrough fallback).
    private SATSolver delegate;
    private int reducedVarCount;
    private int[] origToReduced = new int[1];
    private boolean[] eliminated = new boolean[1];

    // Reverse-order model extension stack: each entry stores
    // [singleLit, rest_0, ..., rest_{k-1}, k + 2].
    // Storing the total entry length (k + 2) at the tail allows O(1) backward traversal.
    private int[] elimStack = new int[256];
    private int elimStackSize;

    private boolean lastSolveSat;
    private boolean[] model = new boolean[1];
    private boolean freed;

    // Scratch buffer for deduplicated clause ingestion.
    private int[] clauseScratch = new int[16];

    SimplifyingSatSolver(SATFactory base, IntSupplier primaryVarsSupplier) {
        this(base, primaryVarsSupplier, MAX_VARS_TO_SIMPLIFY, MAX_CLAUSES_TO_SIMPLIFY, MAX_LITS_TO_SIMPLIFY);
    }

    /** Package-private constructor allowing tests to exercise size-limit passthrough transitions cleanly. */
    SimplifyingSatSolver(
            SATFactory base,
            IntSupplier primaryVarsSupplier,
            int maxVarsToSimplify,
            int maxClausesToSimplify,
            int maxLitsToSimplify) {
        if (maxVarsToSimplify < 0 || maxClausesToSimplify < 0 || maxLitsToSimplify < 0) {
            throw new IllegalArgumentException("Simplification limits must be non-negative");
        }
        this.base = base;
        this.primaryVarsSupplier = primaryVarsSupplier;
        this.maxVarsToSimplify = maxVarsToSimplify;
        this.maxClausesToSimplify = maxClausesToSimplify;
        this.maxLitsToSimplify = maxLitsToSimplify;
    }

    @Override
    public int numberOfVariables() {
        return totalVars;
    }

    @Override
    public int numberOfClauses() {
        return totalClauses;
    }

    @Override
    public void addVariables(int numVars) {
        checkNotFreed();
        if (numVars < 0) {
            throw new IllegalArgumentException("numVars < 0: " + numVars);
        }
        if (numVars == 0) {
            return;
        }
        int nextTotalVars = totalVars + numVars;
        if (nextTotalVars < totalVars) {
            throw new IllegalArgumentException("Variable count overflow");
        }
        if (passthrough) {
            delegate.addVariables(numVars);
            totalVars = nextTotalVars;
            return;
        }
        if (delegate == null && nextTotalVars > maxVarsToSimplify) {
            switchToPassthrough(nextTotalVars);
            return;
        }
        ensureVarCapacity(nextTotalVars);
        if (delegate != null) {
            delegate.addVariables(numVars);
            for (int v = totalVars + 1; v <= nextTotalVars; v++) {
                origToReduced[v] = ++reducedVarCount;
            }
        }
        totalVars = nextTotalVars;
    }

    @Override
    public boolean addClause(int[] lits) {
        checkNotFreed();
        int n = lits.length;
        if (n == 0) {
            triviallyUnsat = true;
            totalClauses++;
            if (delegate != null) {
                delegate.addClause(lits);
            }
            return false;
        }
        if (passthrough) {
            for (int i = 0; i < n; i++) {
                validateLiteral(lits[i]);
            }
            if (triviallyUnsat) {
                totalClauses++;
                return false;
            }
            boolean added = delegate.addClause(lits);
            if (added) {
                totalClauses++;
            }
            return added;
        }
        if (triviallyUnsat) {
            for (int i = 0; i < n; i++) {
                validateLiteral(lits[i]);
            }
            totalClauses++;
            return false;
        }
        int cleanedLen = deduplicateClause(lits, n);
        if (cleanedLen < 0) {
            // Tautology (contains both x and -x): always satisfied.
            return true;
        }
        if (delegate == null
                && (rawClauseCount >= maxClausesToSimplify
                        || (long) rawLitsSize + cleanedLen > maxLitsToSimplify)) {
            int[] current = Arrays.copyOf(clauseScratch, cleanedLen);
            switchToPassthrough(totalVars);
            boolean added = delegate.addClause(current);
            if (added) {
                totalClauses++;
            }
            return added;
        }
        totalClauses++;
        if (rawLits != null) {
            appendRawClause(clauseScratch, cleanedLen);
        }
        if (delegate != null) {
            boolean touchesEliminated = false;
            for (int i = 0; i < cleanedLen; i++) {
                int v = Math.abs(clauseScratch[i]);
                if (eliminated[v]) {
                    touchesEliminated = true;
                    break;
                }
            }
            if (touchesEliminated) {
                // Safety fallback: freeze every variable in this post-solve clause and rebuild
                // on the next solve() from the full raw clause history.
                for (int i = 0; i < cleanedLen; i++) {
                    extraFrozen[Math.abs(clauseScratch[i])] = true;
                }
                resetDelegate();
                return true;
            }
            int[] mapped = new int[cleanedLen];
            for (int i = 0; i < cleanedLen; i++) {
                int lit = clauseScratch[i];
                int v = Math.abs(lit);
                int rv = origToReduced[v];
                if (rv == 0) {
                    delegate.addVariables(1);
                    rv = ++reducedVarCount;
                    origToReduced[v] = rv;
                }
                mapped[i] = lit > 0 ? rv : -rv;
            }
            return delegate.addClause(mapped);
        }
        return true;
    }

    @Override
    public boolean solve() throws SATAbortedException {
        checkNotFreed();
        lastSolveSat = false;
        if (triviallyUnsat) {
            return false;
        }
        if (delegate == null) {
            buildAndLoadDelegate();
            if (triviallyUnsat) {
                return false;
            }
        }
        boolean sat = delegate.solve();
        lastSolveSat = sat;
        if (sat && !passthrough) {
            reconstructModel();
        }
        return sat;
    }

    @Override
    public boolean valueOf(int variable) {
        checkNotFreed();
        if (!lastSolveSat) {
            throw new IllegalStateException("No satisfying assignment available");
        }
        if (variable < 1 || variable > totalVars) {
            throw new IllegalArgumentException("Variable out of range: " + variable);
        }
        return passthrough ? delegate.valueOf(variable) : model[variable];
    }

    @Override
    public void free() {
        if (freed) {
            return;
        }
        freed = true;
        resetDelegate();
        releaseSimplifierState();
    }

    /** Visible for testing: number of variables eliminated during the active simplification pass. */
    int eliminatedVariableCount() {
        if (passthrough || eliminated == null) {
            return 0;
        }
        int count = 0;
        for (int v = 1; v <= totalVars; v++) {
            if (eliminated[v]) {
                count++;
            }
        }
        return count;
    }

    /** Visible for testing: number of variables passed to the underlying delegate solver. */
    int delegateVariableCount() {
        return passthrough ? totalVars : reducedVarCount;
    }

    /** Visible for testing: whether buffering switched to direct delegate passthrough. */
    boolean isPassthrough() {
        return passthrough;
    }

    /** Visible for testing: whether the raw clause buffer is currently retained on the Java heap. */
    boolean hasRawBuffer() {
        return rawLits != null;
    }

    private void checkNotFreed() {
        if (freed) {
            throw new IllegalStateException("SATSolver has already been freed");
        }
    }

    private void resetDelegate() {
        if (delegate != null) {
            delegate.free();
            delegate = null;
        }
        reducedVarCount = 0;
        elimStackSize = 0;
        lastSolveSat = false;
        if (eliminated != null) {
            Arrays.fill(eliminated, 0, Math.min(eliminated.length, totalVars + 1), false);
        }
        if (origToReduced != null) {
            Arrays.fill(origToReduced, 0, Math.min(origToReduced.length, totalVars + 1), 0);
        }
    }

    private void releaseSimplifierState() {
        rawLits = null;
        rawOffsets = null;
        rawLitsSize = 0;
        rawClauseCount = 0;
        litStamp = null;
        extraFrozen = null;
        origToReduced = null;
        eliminated = null;
        elimStack = null;
        elimStackSize = 0;
        model = null;
        clauseScratch = null;
    }

    private void ensureVarCapacity(int vars) {
        int needed = vars + 1;
        if (litStamp.length < needed) {
            int cap = growCapacity(litStamp.length, needed);
            if (delegate == null && maxVarsToSimplify < Integer.MAX_VALUE - 1) {
                int softMax = maxVarsToSimplify + 1;
                if (cap > softMax) {
                    cap = Math.max(needed, softMax);
                }
            }
            litStamp = Arrays.copyOf(litStamp, cap);
            extraFrozen = Arrays.copyOf(extraFrozen, cap);
            origToReduced = Arrays.copyOf(origToReduced, cap);
            eliminated = Arrays.copyOf(eliminated, cap);
            model = Arrays.copyOf(model, cap);
        }
    }

    private static int growCapacity(int current, int needed) {
        long doubled = (long) current * 2L;
        int cap = (int) Math.min(Integer.MAX_VALUE - 8L, Math.max(needed, doubled));
        return Math.max(needed, cap);
    }

    private int nextStamp() {
        if (stamp == Integer.MAX_VALUE) {
            Arrays.fill(litStamp, 0);
            stamp = 1;
        } else {
            stamp++;
        }
        return stamp;
    }

    /**
     * Validates literals, deduplicates repeated literals, and detects tautologies.
     * Writes deduplicated literals into {@link #clauseScratch} and returns the
     * cleaned length, or {@code -1} if the clause is a tautology.
     */
    private int deduplicateClause(int[] lits, int n) {
        if (clauseScratch.length < n) {
            clauseScratch = new int[growCapacity(clauseScratch.length, n)];
        }
        if (n == 1) {
            int l0 = lits[0];
            validateLiteral(l0);
            clauseScratch[0] = l0;
            return 1;
        }
        if (n == 2) {
            int l0 = lits[0];
            int l1 = lits[1];
            validateLiteral(l0);
            validateLiteral(l1);
            if (l0 == -l1) {
                return -1;
            }
            clauseScratch[0] = l0;
            if (l0 == l1) {
                return 1;
            }
            clauseScratch[1] = l1;
            return 2;
        }
        int s = nextStamp();
        int out = 0;
        for (int i = 0; i < n; i++) {
            int lit = lits[i];
            int v = validateLiteral(lit);
            int expected = lit > 0 ? s : -s;
            int prev = litStamp[v];
            if (prev == -expected) {
                return -1;
            }
            if (prev != expected) {
                litStamp[v] = expected;
                clauseScratch[out++] = lit;
            }
        }
        return out;
    }

    private int validateLiteral(int lit) {
        if (lit == 0 || lit == Integer.MIN_VALUE) {
            throw new IllegalArgumentException("Invalid literal: " + lit);
        }
        int v = Math.abs(lit);
        if (v > totalVars) {
            throw new IllegalArgumentException("Literal " + lit + " exceeds variable count " + totalVars);
        }
        return v;
    }

    private void appendRawClause(int[] lits, int len) {
        int neededLits = rawLitsSize + len;
        if (neededLits > rawLits.length) {
            int newCap = growCapacity(rawLits.length, neededLits);
            if (delegate == null && newCap > maxLitsToSimplify) {
                newCap = Math.max(neededLits, maxLitsToSimplify);
            }
            rawLits = Arrays.copyOf(rawLits, newCap);
        }
        System.arraycopy(lits, 0, rawLits, rawLitsSize, len);
        rawLitsSize = neededLits;
        rawClauseCount++;
        if (rawClauseCount >= rawOffsets.length) {
            int newCap = growCapacity(rawOffsets.length, rawClauseCount + 1);
            if (delegate == null && maxClausesToSimplify < Integer.MAX_VALUE - 1) {
                int softMax = maxClausesToSimplify + 1;
                if (newCap > softMax) {
                    newCap = Math.max(rawClauseCount + 1, softMax);
                }
            }
            rawOffsets = Arrays.copyOf(rawOffsets, newCap);
        }
        rawOffsets[rawClauseCount] = rawLitsSize;
    }

    private void buildAndLoadDelegate() {
        Arrays.fill(eliminated, 0, totalVars + 1, false);
        Arrays.fill(origToReduced, 0, totalVars + 1, 0);
        elimStackSize = 0;
        reducedVarCount = 0;

        if (cachedFrozenPrefix == Integer.MIN_VALUE) {
            cachedFrozenPrefix = primaryVarsSupplier != null ? primaryVarsSupplier.getAsInt() : -1;
        }
        int rawPrimary = cachedFrozenPrefix;
        if (rawPrimary < 0
                || rawPrimary >= totalVars
                || rawClauseCount < MIN_CLAUSES_TO_SIMPLIFY
                || totalVars > maxVarsToSimplify
                || rawClauseCount > maxClausesToSimplify
                || rawLitsSize > maxLitsToSimplify) {
            switchToPassthrough(totalVars);
            return;
        }
        if (!simplifyAndLoad(rawPrimary)) {
            triviallyUnsat = true;
        }
    }

    /**
     * Instantiates the delegate solver, flushes all buffered clauses unmodified,
     * releases all Java-side simplifier buffers, and switches to direct streaming
     * passthrough mode.
     */
    private void switchToPassthrough(int targetTotalVars) {
        SATSolver solver = base.instance();
        try {
            if (targetTotalVars > 0) {
                solver.addVariables(targetTotalVars);
            }
            if (triviallyUnsat) {
                solver.addClause(new int[0]);
            } else {
                int[][] sendBufs = new int[9][];
                for (int c = 0; c < rawClauseCount; c++) {
                    int start = rawOffsets[c];
                    int len = rawOffsets[c + 1] - start;
                    int[] buf = getSendBuf(len, sendBufs);
                    System.arraycopy(rawLits, start, buf, 0, len);
                    solver.addClause(buf);
                }
            }
            this.totalVars = targetTotalVars;
            this.delegate = solver;
            this.passthrough = true;
            this.reducedVarCount = targetTotalVars;
            releaseSimplifierState();
        } catch (RuntimeException | Error e) {
            solver.free();
            throw e;
        }
    }

    private static int[] getSendBuf(int len, int[][] sendBufs) {
        if (len < sendBufs.length) {
            int[] buf = sendBufs[len];
            if (buf == null) {
                buf = new int[len];
                sendBufs[len] = buf;
            }
            return buf;
        }
        return new int[len];
    }

    /**
     * Eliminates 1-occurrence and pure auxiliary variables ({@code v > frozenPrefix}
     * and not in {@link #extraFrozen}) with bounded resolvent length and fanout,
     * using a flat primitive clause arena and flat linked-list occurrence pool,
     * then loads the reduced CNF into a fresh delegate solver.
     *
     * @return {@code false} if an empty clause (UNSAT) was derived during elimination
     */
    private boolean simplifyAndLoad(int frozenPrefix) {
        int auxCount = totalVars - frozenPrefix;
        int[] posHead = new int[auxCount];
        int[] negHead = new int[auxCount];
        Arrays.fill(posHead, -1);
        Arrays.fill(negHead, -1);
        int[] posCount = new int[auxCount];
        int[] negCount = new int[auxCount];

        // Flat clause arena: clauseStart[cid] holds the offset in clauseData (or -1 if deleted);
        // clauseData[pos] stores len, followed by clauseData[pos + 1 .. pos + len].
        int initClauseCap = Math.max(rawClauseCount + 16, rawClauseCount + rawClauseCount / 4);
        int[] clauseStart = new int[initClauseCap];
        int activeSize = rawClauseCount;

        int initDataSize = rawLitsSize + rawClauseCount;
        int initDataCap = Math.max(initDataSize + 64, initDataSize + initDataSize / 4);
        int[] clauseData = new int[initDataCap];
        int clauseDataSize = 0;

        // Flat singly-linked occurrence node pool (zero per-variable object allocations).
        int initOccCap = Math.max(rawLitsSize + 64, 256);
        int[] occCid = new int[initOccCap];
        int[] occNext = new int[initOccCap];
        int occSize = 0;

        for (int c = 0; c < rawClauseCount; c++) {
            int start = rawOffsets[c];
            int end = rawOffsets[c + 1];
            int len = end - start;
            clauseStart[c] = clauseDataSize;
            clauseData[clauseDataSize++] = len;
            System.arraycopy(rawLits, start, clauseData, clauseDataSize, len);
            for (int i = 0; i < len; i++) {
                int lit = rawLits[start + i];
                int v = Math.abs(lit);
                if (v > frozenPrefix && !extraFrozen[v]) {
                    int idx = v - frozenPrefix - 1;
                    int node = occSize++;
                    occCid[node] = c;
                    if (lit > 0) {
                        occNext[node] = posHead[idx];
                        posHead[idx] = node;
                        posCount[idx]++;
                    } else {
                        occNext[node] = negHead[idx];
                        negHead[idx] = node;
                        negCount[idx]++;
                    }
                }
            }
            clauseDataSize += len;
        }

        // Log2-bucketed worklist seeded in descending variable order: Kodkod's CBCFactory allocates
        // Tseitin gates bottom-up, so descending + min-fanout bucket drains binary AND/OR trees
        // top-down in O(N) resolvents (and O(N log N) even if numbered top-down). A total resolvent
        // budget bounds worst-case work and arena growth linearly on arbitrary DAGs.
        final int numBuckets = 8;
        IntQueue[] buckets = new IntQueue[numBuckets];
        for (int b = 0; b < numBuckets; b++) {
            buckets[b] = new IntQueue();
        }
        byte[] queuedMask = new byte[auxCount];
        for (int idx = auxCount - 1; idx >= 0; idx--) {
            int v = frozenPrefix + 1 + idx;
            if (extraFrozen[v]) {
                continue;
            }
            int b = candidateBucket(posCount[idx], negCount[idx]);
            if (b >= 0) {
                buckets[b].enqueue(v);
                queuedMask[idx] |= (byte) (1 << b);
            }
        }

        int[] resData = new int[256];
        int[] resOffsets = new int[65];
        int[] resLits = new int[MAX_RESOLVENT_LEN];
        IntList posLive = new IntList();
        IntList negLive = new IntList();
        IntList touched = new IntList();
        long maxResolvents = Math.min(MAX_TOTAL_RESOLVENTS, Math.max((long) rawClauseCount * 8L, 65_536L));
        long totalResolvents = 0L;

        while (totalResolvents < maxResolvents) {
            int b = -1;
            for (int k = 0; k < numBuckets; k++) {
                if (!buckets[k].isEmpty()) {
                    b = k;
                    break;
                }
            }
            if (b < 0) {
                break;
            }
            int v = buckets[b].dequeue();
            int idx = v - frozenPrefix - 1;
            queuedMask[idx] &= (byte) ~(1 << b);
            if (eliminated[v] || extraFrozen[v]) {
                continue;
            }
            int pc = posCount[idx];
            int nc = negCount[idx];
            int curBucket = candidateBucket(pc, nc);
            if (curBucket < 0) {
                continue;
            }
            if (curBucket > b) {
                int bit = 1 << curBucket;
                if ((queuedMask[idx] & bit) == 0) {
                    buckets[curBucket].enqueue(v);
                    queuedMask[idx] |= (byte) bit;
                }
                continue;
            }

            // Pure auxiliary literal: satisfies every clause containing it with 0 resolvents.
            if (pc == 0 || nc == 0) {
                int pureLit = pc > 0 ? v : -v;
                int[] heads = pc > 0 ? posHead : negHead;
                collectLiveClauses(heads, idx, clauseStart, occCid, occNext, posLive);
                eliminated[v] = true;
                pushElimRecord(pureLit, null, 0, 0);
                touched.clear();
                for (int i = posLive.size - 1; i >= 0; i--) {
                    int cid = posLive.data[i];
                    int pos = clauseStart[cid];
                    if (pos < 0) {
                        continue;
                    }
                    clauseStart[cid] = -1;
                    int len = clauseData[pos];
                    int end = pos + 1 + len;
                    for (int k = pos + 1; k < end; k++) {
                        int lit = clauseData[k];
                        int u = Math.abs(lit);
                        if (u > frozenPrefix && u != v && !extraFrozen[u] && !eliminated[u]) {
                            int uidx = u - frozenPrefix - 1;
                            if (lit > 0) {
                                posCount[uidx]--;
                            } else {
                                negCount[uidx]--;
                            }
                            touched.add(u);
                        }
                    }
                }
                posHead[idx] = -1;
                negHead[idx] = -1;
                posCount[idx] = 0;
                negCount[idx] = 0;
                enqueueTouched(touched, frozenPrefix, extraFrozen, eliminated, posCount, negCount, buckets, queuedMask);
                continue;
            }

            collectLiveClauses(posHead, idx, clauseStart, occCid, occNext, posLive);
            collectLiveClauses(negHead, idx, clauseStart, occCid, occNext, negLive);

            // Pick the 1-occurrence side (when both are 1, prefer the shorter clause for the model stack).
            boolean singlePos;
            if (pc == 1 && nc == 1) {
                int pLen = clauseData[clauseStart[posLive.data[0]]];
                int nLen = clauseData[clauseStart[negLive.data[0]]];
                singlePos = pLen <= nLen;
            } else {
                singlePos = (pc == 1);
            }
            int singleLit = singlePos ? v : -v;
            int singleCid = singlePos ? posLive.data[0] : negLive.data[0];
            int singlePosIdx = clauseStart[singleCid];
            int singleLen = clauseData[singlePosIdx];
            IntList otherOcc = singlePos ? negLive : posLive;
            int otherCount = otherOcc.size;
            // Binary/unit singleClause never increases clause length or total literals regardless of fanout;
            // cap fanout only when singleClause has >= 3 literals to prevent literal blowup.
            if ((singleLen > 2 && otherCount > MAX_MULTI_LIT_FANOUT)
                    || singleLen - 1 > MAX_RESOLVENT_LEN) {
                continue;
            }

            // Compute all resolvents into flat scratch arrays before mutating anything;
            // abort if any resolvent exceeds MAX_RESOLVENT_LEN.
            int resCount = 0;
            int resDataSize = 0;
            resOffsets[0] = 0;
            boolean ok = true;
            int singleEnd = singlePosIdx + 1 + singleLen;
            for (int i = 0; i < otherCount; i++) {
                int otherCid = otherOcc.data[i];
                int otherPosIdx = clauseStart[otherCid];
                int otherLen = clauseData[otherPosIdx];
                int otherEnd = otherPosIdx + 1 + otherLen;
                int s = nextStamp();
                int rLen = 0;
                boolean taut = false;
                for (int k = singlePosIdx + 1; k < singleEnd; k++) {
                    int lit = clauseData[k];
                    if (lit == singleLit) {
                        continue;
                    }
                    int u = Math.abs(lit);
                    litStamp[u] = lit > 0 ? s : -s;
                    resLits[rLen++] = lit;
                }
                for (int k = otherPosIdx + 1; k < otherEnd; k++) {
                    int lit = clauseData[k];
                    if (lit == -singleLit) {
                        continue;
                    }
                    int u = Math.abs(lit);
                    int expected = lit > 0 ? s : -s;
                    int prev = litStamp[u];
                    if (prev == -expected) {
                        taut = true;
                        break;
                    }
                    if (prev != expected) {
                        if (rLen >= MAX_RESOLVENT_LEN) {
                            ok = false;
                            break;
                        }
                        litStamp[u] = expected;
                        resLits[rLen++] = lit;
                    }
                }
                if (!ok) {
                    break;
                }
                if (taut) {
                    continue;
                }
                if (rLen == 0) {
                    // Derived empty clause -> UNSAT!
                    return false;
                }
                if (resDataSize + rLen > resData.length) {
                    resData = Arrays.copyOf(resData, growCapacity(resData.length, resDataSize + rLen));
                }
                System.arraycopy(resLits, 0, resData, resDataSize, rLen);
                resDataSize += rLen;
                resCount++;
                if (resCount >= resOffsets.length) {
                    resOffsets = Arrays.copyOf(resOffsets, growCapacity(resOffsets.length, resCount + 1));
                }
                resOffsets[resCount] = resDataSize;
            }
            if (!ok) {
                continue;
            }

            // Commit elimination of v.
            eliminated[v] = true;
            pushElimRecord(singleLit, clauseData, singlePosIdx + 1, singleLen);
            totalResolvents += resCount;

            touched.clear();
            // Delete singleClause and all clauses in otherOcc.
            clauseStart[singleCid] = -1;
            for (int k = singlePosIdx + 1; k < singleEnd; k++) {
                int lit = clauseData[k];
                int u = Math.abs(lit);
                if (u > frozenPrefix && u != v && !extraFrozen[u] && !eliminated[u]) {
                    int uidx = u - frozenPrefix - 1;
                    if (lit > 0) {
                        posCount[uidx]--;
                    } else {
                        negCount[uidx]--;
                    }
                    touched.add(u);
                }
            }
            for (int i = otherCount - 1; i >= 0; i--) {
                int cid = otherOcc.data[i];
                int pos = clauseStart[cid];
                if (pos < 0) {
                    continue;
                }
                clauseStart[cid] = -1;
                int len = clauseData[pos];
                int end = pos + 1 + len;
                for (int k = pos + 1; k < end; k++) {
                    int lit = clauseData[k];
                    int u = Math.abs(lit);
                    if (u > frozenPrefix && u != v && !extraFrozen[u] && !eliminated[u]) {
                        int uidx = u - frozenPrefix - 1;
                        if (lit > 0) {
                            posCount[uidx]--;
                        } else {
                            negCount[uidx]--;
                        }
                        touched.add(u);
                    }
                }
            }
            posHead[idx] = -1;
            negHead[idx] = -1;
            posCount[idx] = 0;
            negCount[idx] = 0;

            // Append non-tautological resolvents to flat arena and occurrence pool.
            if (activeSize + resCount > clauseStart.length) {
                clauseStart = Arrays.copyOf(clauseStart, growCapacity(clauseStart.length, activeSize + resCount));
            }
            int neededData = clauseDataSize + resDataSize + resCount;
            if (neededData > clauseData.length) {
                clauseData = Arrays.copyOf(clauseData, growCapacity(clauseData.length, neededData));
            }
            if (occSize + resDataSize > occCid.length) {
                int newCap = growCapacity(occCid.length, occSize + resDataSize);
                occCid = Arrays.copyOf(occCid, newCap);
                occNext = Arrays.copyOf(occNext, newCap);
            }
            for (int i = 0; i < resCount; i++) {
                int rStart = resOffsets[i];
                int rLen = resOffsets[i + 1] - rStart;
                int cid = activeSize++;
                clauseStart[cid] = clauseDataSize;
                clauseData[clauseDataSize++] = rLen;
                System.arraycopy(resData, rStart, clauseData, clauseDataSize, rLen);
                for (int k = 0; k < rLen; k++) {
                    int lit = resData[rStart + k];
                    int u = Math.abs(lit);
                    if (u > frozenPrefix && !extraFrozen[u] && !eliminated[u]) {
                        int uidx = u - frozenPrefix - 1;
                        int node = occSize++;
                        occCid[node] = cid;
                        if (lit > 0) {
                            occNext[node] = posHead[uidx];
                            posHead[uidx] = node;
                            posCount[uidx]++;
                        } else {
                            occNext[node] = negHead[uidx];
                            negHead[uidx] = node;
                            negCount[uidx]++;
                        }
                    }
                }
                clauseDataSize += rLen;
            }

            // Re-enqueue neighbors whose occurrence count may now qualify.
            enqueueTouched(touched, frozenPrefix, extraFrozen, eliminated, posCount, negCount, buckets, queuedMask);
        }

        // Release occurrence and worklist memory before loading into the delegate solver.
        posHead = null;
        negHead = null;
        posCount = null;
        negCount = null;
        occCid = null;
        occNext = null;
        queuedMask = null;
        buckets = null;
        posLive = null;
        negLive = null;
        touched = null;
        resData = null;
        resOffsets = null;

        // Map frozen primary variables 1..frozenPrefix identically to 1..frozenPrefix,
        // and compact surviving auxiliary variables in ascending original ID order.
        for (int v = 1; v <= frozenPrefix; v++) {
            origToReduced[v] = v;
        }
        boolean[] auxUsed = new boolean[auxCount];
        for (int c = 0; c < activeSize; c++) {
            int pos = clauseStart[c];
            if (pos < 0) {
                continue;
            }
            int len = clauseData[pos];
            int end = pos + 1 + len;
            for (int i = pos + 1; i < end; i++) {
                int v = Math.abs(clauseData[i]);
                if (v > frozenPrefix) {
                    auxUsed[v - frozenPrefix - 1] = true;
                }
            }
        }
        reducedVarCount = frozenPrefix;
        for (int idx = 0; idx < auxCount; idx++) {
            if (auxUsed[idx]) {
                origToReduced[frozenPrefix + 1 + idx] = ++reducedVarCount;
            }
        }

        SATSolver solver = base.instance();
        try {
            if (reducedVarCount > 0) {
                solver.addVariables(reducedVarCount);
            }
            int[][] sendBufs = new int[9][];
            for (int c = 0; c < activeSize; c++) {
                int pos = clauseStart[c];
                if (pos < 0) {
                    continue;
                }
                int len = clauseData[pos];
                int[] mapped = getSendBuf(len, sendBufs);
                for (int i = 0; i < len; i++) {
                    int lit = clauseData[pos + 1 + i];
                    int rv = origToReduced[Math.abs(lit)];
                    mapped[i] = lit > 0 ? rv : -rv;
                }
                solver.addClause(mapped);
            }
            this.delegate = solver;
            if (elimStackSize == 0) {
                // No variables were eliminated, so no post-solve clause can trigger a rebuild.
                rawLits = null;
                rawOffsets = null;
                rawLitsSize = 0;
                rawClauseCount = 0;
            }
            return true;
        } catch (RuntimeException | Error e) {
            solver.free();
            throw e;
        }
    }

    /**
     * Collects all live clause IDs from {@code heads[idx]} into {@code out},
     * unlinking deleted clause nodes in place so each dead entry is visited at most once.
     */
    private static void collectLiveClauses(
            int[] heads,
            int idx,
            int[] clauseStart,
            int[] occCid,
            int[] occNext,
            IntList out) {
        out.clear();
        int prev = -1;
        int node = heads[idx];
        while (node >= 0) {
            int next = occNext[node];
            int cid = occCid[node];
            if (clauseStart[cid] >= 0) {
                out.add(cid);
                prev = node;
            } else {
                if (prev < 0) {
                    heads[idx] = next;
                } else {
                    occNext[prev] = next;
                }
            }
            node = next;
        }
        // Linked lists are prepended in ascending cid order, so reverse to preserve
        // original ascending clause order for deterministic resolvent emission.
        for (int lo = 0, hi = out.size - 1; lo < hi; lo++, hi--) {
            int tmp = out.data[lo];
            out.data[lo] = out.data[hi];
            out.data[hi] = tmp;
        }
    }

    private static void enqueueTouched(
            IntList touched,
            int frozenPrefix,
            boolean[] extraFrozen,
            boolean[] eliminated,
            int[] posCount,
            int[] negCount,
            IntQueue[] buckets,
            byte[] queuedMask) {
        for (int i = 0; i < touched.size; i++) {
            int u = touched.data[i];
            int uidx = u - frozenPrefix - 1;
            if (eliminated[u] || extraFrozen[u]) {
                continue;
            }
            int b = candidateBucket(posCount[uidx], negCount[uidx]);
            if (b >= 0) {
                int bit = 1 << b;
                if ((queuedMask[uidx] & bit) == 0) {
                    buckets[b].enqueue(u);
                    queuedMask[uidx] |= (byte) bit;
                }
            }
        }
    }

    /**
     * Returns priority bucket {@code 0..7} for a 1-occurrence or pure auxiliary candidate,
     * or {@code -1} if the variable does not qualify.
     * Bucket 0: pure literal; buckets 1..7: fanout 1..2, 3..4, 5..8, 9..16, 17..32, 33..64, >64.
     */
    private static int candidateBucket(int posCount, int negCount) {
        if (posCount == 0 && negCount == 0) {
            return -1;
        }
        if (posCount == 0 || negCount == 0) {
            return 0;
        }
        if (posCount > 1 && negCount > 1) {
            return -1;
        }
        int fanout = Math.max(posCount, negCount);
        if (fanout <= 2) {
            return 1;
        }
        if (fanout <= 4) {
            return 2;
        }
        if (fanout <= 8) {
            return 3;
        }
        if (fanout <= 16) {
            return 4;
        }
        if (fanout <= 32) {
            return 5;
        }
        if (fanout <= 64) {
            return 6;
        }
        return 7;
    }

    /**
     * Pushes an elimination record for {@code singleLit} and the remaining literals
     * of {@code lits[start .. start + len - 1]} (excluding {@code singleLit}) onto {@link #elimStack}.
     * Format: {@code [singleLit, rest_0, ..., rest_{k-1}, k + 2]}.
     */
    private void pushElimRecord(int singleLit, int[] lits, int start, int len) {
        int restCount = lits == null ? 0 : len - 1;
        int recordLen = restCount + 2;
        if (elimStackSize + recordLen > elimStack.length) {
            elimStack = Arrays.copyOf(elimStack, growCapacity(elimStack.length, elimStackSize + recordLen));
        }
        elimStack[elimStackSize++] = singleLit;
        if (lits != null) {
            int end = start + len;
            for (int i = start; i < end; i++) {
                int lit = lits[i];
                if (lit != singleLit) {
                    elimStack[elimStackSize++] = lit;
                }
            }
        }
        elimStack[elimStackSize++] = recordLen;
    }

    /**
     * Extends the delegate's satisfying assignment to all {@code 1..totalVars}
     * by unwinding {@link #elimStack} in reverse elimination order.
     */
    private void reconstructModel() {
        Arrays.fill(model, 0, totalVars + 1, false);
        for (int v = 1; v <= totalVars; v++) {
            int rv = origToReduced[v];
            if (rv > 0) {
                model[v] = delegate.valueOf(rv);
            }
        }
        int pos = elimStackSize;
        while (pos > 0) {
            int recordLen = elimStack[pos - 1];
            int start = pos - recordLen;
            int singleLit = elimStack[start];
            boolean restSatisfied = false;
            for (int i = start + 1; i < pos - 1; i++) {
                int lit = elimStack[i];
                if ((lit > 0) == model[Math.abs(lit)]) {
                    restSatisfied = true;
                    break;
                }
            }
            // If rest already satisfies singleClause, set singleLit=false so -singleLit satisfies
            // every deleted clause of the opposite polarity; otherwise set singleLit=true.
            int v = Math.abs(singleLit);
            model[v] = singleLit > 0 ? !restSatisfied : restSatisfied;
            pos = start;
        }
    }

    private static final class IntList {
        int[] data = new int[8];
        int size;

        void add(int val) {
            if (size == data.length) {
                data = Arrays.copyOf(data, growCapacity(data.length, size + 1));
            }
            data[size++] = val;
        }

        void clear() {
            size = 0;
        }
    }

    private static final class IntQueue {
        int[] data = new int[16];
        int head;
        int tail;
        int size;

        boolean isEmpty() {
            return size == 0;
        }

        void enqueue(int val) {
            if (size == data.length) {
                int[] next = new int[growCapacity(data.length, size + 1)];
                int first = data.length - head;
                System.arraycopy(data, head, next, 0, first);
                System.arraycopy(data, 0, next, first, head);
                data = next;
                head = 0;
                tail = size;
            }
            data[tail] = val;
            if (++tail == data.length) {
                tail = 0;
            }
            size++;
        }

        int dequeue() {
            int val = data[head];
            if (++head == data.length) {
                head = 0;
            }
            size--;
            return val;
        }
    }
}
