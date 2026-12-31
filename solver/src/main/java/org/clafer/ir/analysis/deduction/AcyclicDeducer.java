package org.clafer.ir.analysis.deduction;

import java.util.Arrays;
import java.util.PrimitiveIterator;
import org.clafer.domain.Domain;
import org.clafer.ir.IrAcyclic;
import org.clafer.ir.IrIntExpr;

/**
 *
 * @author jimmy
 */
class AcyclicDeducer implements BoolDeducer<IrAcyclic> {

    @Override
    public void deduce(IrAcyclic ir, Deduction deduction) {
        IrIntExpr[] edges = ir.getEdges();
        int n = edges.length;
        boolean allowAbsent = ir.isAllowAbsent();
        int maxVal = allowAbsent ? n + 1 : n;
        int[] visited = new int[n];
        Arrays.fill(visited, -1);
        for (int i = 0; i < n; i++) {
            deduction.greaterThanEqual(edges[i], 0);
            deduction.lessThanEqual(edges[i], maxVal);
            int cur = i;
            deduction.notEqual(edges[cur], i);
            while (visited[cur] != i && edges[cur].getDomain().isConstant()) {
                visited[cur] = i;
                cur = edges[cur].getLowBound();
                if (cur < 0 || cur >= n) {
                    break;
                }
                deduction.notEqual(edges[cur], i);
                if (allowAbsent) {
                    deduction.notEqual(edges[cur], n + 1);
                }
            }
        }
        // Reverse BFS from nodes whose domain allows the terminal sink (n):
        // any node without a path to a sink cannot have a live outgoing edge.
        boolean[] reachable = new boolean[n];
        int[] queue = new int[n];
        int qHead = 0;
        int qTail = 0;
        int[] revHead = new int[n];
        Arrays.fill(revHead, -1);
        int[] revFrom = new int[Math.max(16, n * 4)];
        int[] revNext = new int[revFrom.length];
        int edgeCount = 0;
        for (int v = 0; v < n; v++) {
            Domain dom = edges[v].getDomain();
            if (dom.contains(n)) {
                reachable[v] = true;
                queue[qTail++] = v;
            } else {
                Domain targets = dom.boundBetween(0, n - 1);
                if (!targets.isEmpty()) {
                    PrimitiveIterator.OfInt it = targets.iterator();
                    while (it.hasNext()) {
                        int u = it.nextInt();
                        if (u == v) {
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
        if (qTail < n) {
            if (!allowAbsent) {
                deduction.fail();
            } else {
                int absent = n + 1;
                for (int v = 0; v < n; v++) {
                    if (!reachable[v]) {
                        deduction.equal(edges[v], absent);
                    }
                }
                for (int v = 0; v < n; v++) {
                    if (reachable[v]) {
                        Domain targets = edges[v].getDomain().boundBetween(0, n - 1);
                        if (!targets.isEmpty()) {
                            PrimitiveIterator.OfInt it = targets.iterator();
                            while (it.hasNext()) {
                                int u = it.nextInt();
                                if (!reachable[u]) {
                                    deduction.notEqual(edges[v], u);
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}
