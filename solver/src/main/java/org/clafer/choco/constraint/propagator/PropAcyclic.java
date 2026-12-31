package org.clafer.choco.constraint.propagator;

import java.util.Arrays;
import org.chocosolver.memory.IStateInt;
import org.chocosolver.solver.constraints.Propagator;
import org.chocosolver.solver.constraints.PropagatorPriority;
import org.chocosolver.solver.exception.ContradictionException;
import org.chocosolver.solver.variables.IntVar;
import org.chocosolver.solver.variables.events.IntEventType;
import org.chocosolver.solver.variables.events.PropagatorEventType;
import org.chocosolver.util.ESat;

/**
 * Enforce no cycles in a functional graph, optionally distinguishing absent
 * nodes that cannot accept incoming edges from live terminal roots.
 *
 * @author jimmy
 */
public class PropAcyclic extends Propagator<IntVar> {

    private final boolean allowAbsent;
    private final IStateInt[] leaders;
    private final boolean[] reachable;
    private final int[] queue;
    private final int[] revHead;
    private int[] revFrom;
    private int[] revNext;

    /**
     * Enforce no cycles. {@code edges[i] = j} implies that there is a directed
     * edge from node i to node j. {@code edges[i] = edges.length} implies that
     * there are no direct edges from node i.
     *
     * @param edges the edges
     */
    public PropAcyclic(IntVar[] edges) {
        this(edges, false);
    }

    /**
     * Enforce no cycles, optionally distinguishing live terminal sinks
     * ({@code edges.length}) from absent nodes ({@code edges.length + 1}).
     * When {@code allowAbsent} is {@code true}, no edge may target an absent
     * node, so every live edge must reach a terminal sink along an acyclic path.
     *
     * @param edges the edges
     * @param allowAbsent whether {@code edges.length + 1} denotes an absent node
     */
    public PropAcyclic(IntVar[] edges, boolean allowAbsent) {
        super(edges, PropagatorPriority.LINEAR, false);
        this.allowAbsent = allowAbsent;
        int n = edges.length;
        this.leaders = new IStateInt[n];
        for (int i = 0; i < n; i++) {
            this.leaders[i] = model.getEnvironment().makeInt(i);
        }
        this.reachable = new boolean[n];
        this.queue = new int[n];
        this.revHead = new int[n];
        int cap = Math.max(16, n * 4);
        this.revFrom = new int[cap];
        this.revNext = new int[cap];
    }

    @Override
    public int getPropagationConditions(int vIdx) {
        return IntEventType.all();
    }

    private int getLeader(int node) {
        int leader = leaders[node].get();
        if (leader == node) {
            return node;
        }
        // Find the real leader.
        int realLeader = getLeader(leader);
        // Remember the real leader.
        if (realLeader != leader) {
            leaders[node].set(realLeader);
        }
        return realLeader;
    }

    @Override
    public void propagate(int evtmask) throws ContradictionException {
        int n = vars.length;
        int maxVal = allowAbsent ? n + 1 : n;
        if (PropagatorEventType.isFullPropagation(evtmask)) {
            for (int i = 0; i < n; i++) {
                vars[i].removeValue(i, this);
                vars[i].updateLowerBound(0, this);
                vars[i].updateUpperBound(maxVal, this);
            }
        }
        boolean changed;
        do {
            changed = false;
            for (int i = 0; i < n; i++) {
                if (vars[i].isInstantiated()) {
                    int val = vars[i].getValue();
                    if (val >= 0 && val < n && leaders[i].get() == i) {
                        changed |= follow(i, val);
                    }
                }
            }
            changed |= pruneUnreachable();
        } while (changed);
    }

    private boolean follow(int follower, int leader) throws ContradictionException {
        assert vars[follower].isInstantiated();
        assert leader >= 0 && leader < vars.length;
        int realLeader = getLeader(leader);
        if (realLeader == follower) {
            fails();
        }
        boolean changed = false;
        if (allowAbsent) {
            changed |= vars[leader].removeValue(vars.length + 1, this);
        }
        for (int i = 0; i < vars.length; i++) {
            if (i != follower && getLeader(i) == follower) {
                assert vars[i].isInstantiated();
                leaders[i].set(realLeader);
                changed |= vars[realLeader].removeValue(i, this);
            }
        }
        leaders[follower].set(realLeader);
        changed |= vars[realLeader].removeValue(follower, this);
        return changed;
    }

    private boolean pruneUnreachable() throws ContradictionException {
        int n = vars.length;
        Arrays.fill(reachable, false);
        Arrays.fill(revHead, -1);
        int qHead = 0;
        int qTail = 0;
        int edgeCount = 0;
        for (int v = 0; v < n; v++) {
            IntVar var = vars[v];
            if (var.contains(n)) {
                reachable[v] = true;
                queue[qTail++] = v;
            } else {
                int ub = Math.min(var.getUB(), n - 1);
                for (int u = var.getLB(); u <= ub; u = var.nextValue(u)) {
                    if (u < 0) {
                        continue;
                    }
                    if (edgeCount == revFrom.length) {
                        int nextCap = revFrom.length * 2;
                        revFrom = Arrays.copyOf(revFrom, nextCap);
                        revNext = Arrays.copyOf(revNext, nextCap);
                    }
                    revFrom[edgeCount] = v;
                    revNext[edgeCount] = revHead[u];
                    revHead[u] = edgeCount++;
                }
            }
        }
        while (qHead < qTail) {
            int u = queue[qHead++];
            for (int e = revHead[u]; e != -1; e = revNext[e]) {
                int v = revFrom[e];
                if (!reachable[v]) {
                    reachable[v] = true;
                    queue[qTail++] = v;
                }
            }
        }
        if (qTail == n) {
            return false;
        }
        if (!allowAbsent) {
            fails();
        }
        boolean changed = false;
        int absent = n + 1;
        for (int v = 0; v < n; v++) {
            if (!reachable[v]) {
                changed |= vars[v].instantiateTo(absent, this);
            }
        }
        for (int v = 0; v < n; v++) {
            if (reachable[v]) {
                IntVar var = vars[v];
                int ub = Math.min(var.getUB(), n - 1);
                for (int u = var.getLB(); u <= ub; ) {
                    int next = var.nextValue(u);
                    if (u >= 0 && !reachable[u]) {
                        changed |= var.removeValue(u, this);
                    }
                    u = next;
                }
            }
        }
        return changed;
    }

    @Override
    public ESat isEntailed() {
        int n = vars.length;
        int maxVal = allowAbsent ? n + 1 : n;
        // Hopefully escape analysis will make these boolean arrays cheap.
        boolean[] visited = new boolean[n];
        boolean[] localVisited = new boolean[n];
        boolean allInstantiated = true;
        for (int i = 0; i < n; i++) {
            if (visited[i]) {
                continue;
            }
            if (vars[i].isInstantiated()) {
                int val = vars[i].getValue();
                if (val < 0 || val > maxVal) {
                    return ESat.FALSE;
                }
                if (val == n || (allowAbsent && val == n + 1)) {
                    visited[i] = true;
                    continue;
                }
                Arrays.fill(localVisited, false);
                int cur = i;
                while (true) {
                    if (localVisited[cur]) {
                        // Cycle
                        return ESat.FALSE;
                    }
                    visited[cur] = localVisited[cur] = true;
                    int next = vars[cur].getValue();
                    if (next < 0 || next > maxVal) {
                        return ESat.FALSE;
                    }
                    if (next == n) {
                        break;
                    }
                    if (allowAbsent && next == n + 1) {
                        // Incoming live edge targets an absent node.
                        return ESat.FALSE;
                    }
                    if (!vars[next].isInstantiated()) {
                        allInstantiated = false;
                        break;
                    }
                    cur = next;
                }
            } else {
                allInstantiated = false;
            }
        }
        return allInstantiated ? ESat.TRUE : ESat.UNDEFINED;
    }

    @Override
    public String toString() {
        return (allowAbsent ? "rootedAcyclic(" : "acyclic(") + Arrays.toString(vars) + ")";
    }
}
