package org.clafer.frontend;

import java.util.*;
import org.clafer.ast.ToAst;
import org.clafer.compiler.ClaferCompiler;
import org.clafer.ig.ClaferModel;
import org.clafer.ig.ClaferModel.*;
import org.clafer.instance.InstanceClafer;
import org.clafer.scope.Scope;
import org.clafer.scope.ScopeFile;
import org.clafer.z3.Z3Backend;
import org.junit.Test;
import static org.junit.Assert.*;

/** Allocation oracle independent of solver symmetry breaking and graph matching. */
public class WsapConformanceTest {
    private record Machine(String name, int capacity) {}
    private record Service(String name, int count, int cpu) {}
    private record Optimum(int free, Set<List<List<Integer>>> allocations) {}
    private static final List<Machine> MACHINES = List.of(
            new Machine("GoogleCA", 10), new Machine("GoogleNY", 16), new Machine("GoogleTX", 14));
    private static final List<Service> SERVICES = List.of(new Service("MailService", 2, 4),
            new Service("SearchService", 2, 3), new Service("CalendarService", 2, 1), new Service("DriveService", 1, 2));

    // A compact model of the published WSAP data, generated without depending on
    // an external checkout. -Dwsap.model can additionally exercise the original.
    private static String source() {
        StringBuilder source = new StringBuilder("""
                //# OPTIONS --minint=-100 --maxint=100
                abstract Requirements
                  cpu ->> integer
                abstract Resources : Requirements
                abstract Service
                  requirements : Requirements
                  machine -> Machine
                  [ this in machine.services ]
                abstract Machine
                  services -> Service *
                    [ this.machine = Machine ]
                  isFree ?
                  [ isFree <=> no services ]
                  limits : Resources
                  utilization : Resources
                    [ cpu = sum services.requirements.cpu ]
                    [ cpu < limits.cpu ]
                abstract Task
                  total_free -> integer = #Machine.isFree
                MyTask : Task
                << max MyTask.total_free >>
                """);
        for (Machine m : MACHINES) source.append(m.name()).append(" : Machine\n  [ limits.cpu = ")
                .append(m.capacity()).append(" ]\n");
        for (Service s : SERVICES) source.append(s.name()).append(" : Service ").append(s.count())
                .append("\n  [ requirements.cpu = ").append(s.cpu()).append(" ]\n");
        return source.toString();
    }

    @Test(timeout = 60000) public void bothBackendsEnumerateTheCompleteOptimalAllocationSet() throws Exception {
        check(ToIr.toIr(source()));
        String original = System.getProperty("wsap.model");
        if (original != null) check(ToIr.read(original));
    }

    private static void check(ToIr.Result input) throws Exception {
        assertEquals(List.of(), input.messages());
        Optimum optimum = oracle();
        assertEquals(1, optimum.free());
        assertEquals(86, optimum.allocations().size());
        var ast = ToAst.toAst(input.model());
        assertEquals(List.of(), ast.diagnostics());
        var scope = ScopeFile.parse(input.scopes().orElseThrow().scopeFile(), "wsap.cfr-scope")
                .applyTo(Scope.defaultScope(1).toScope(), ast.model());
        var choco = ClaferCompiler.compile(ast.model(), scope, ast.objectives());
        choco.limitTime(20000);
        Set<List<List<Integer>>> actual = new HashSet<>();
        int count = 0;
        while (choco.find()) {
            assertTrue("Unbounded enumeration", ++count <= 1000);
            assertArrayEquals(new int[]{optimum.free()}, choco.optimalValues());
            actual.add(allocation(new ClaferModel(Arrays.stream(choco.instance().getTopClafers())
                    .map(WsapConformanceTest::raw).toList()), optimum.free()));
        }
        assertEquals(optimum.allocations(), actual);
        // Choco-solver currently retains renamed service instances. Do not require that
        // duplication: improving its symmetry breaking must keep passing here.
        try (var z3 = new Z3Backend(input)) {
            actual.clear();
            org.clafer.ig.Solution.Instance instance;
            while ((instance = z3.nextInstance()) != null) {
                assertEquals(1, z3.objectiveValues().size());
                assertEquals(optimum.free(), integer(z3.objectiveValues().getFirst()));
                assertTrue("Repeated Z3 allocation", actual.add(allocation(instance.model(), optimum.free())));
            }
            assertEquals(optimum.allocations(), actual);
        }
    }

    private static Optimum oracle() {
        List<Integer> costs = SERVICES.stream().flatMap(s -> Collections.nCopies(s.count(), s.cpu()).stream()).toList();
        int possibilities = 1;
        for (int ignored : costs) possibilities *= MACHINES.size();
        int best = -1;
        Set<List<List<Integer>>> allocations = new HashSet<>();
        for (int encoded = 0; encoded < possibilities; encoded++) {
            int remaining = encoded;
            List<Integer> assignment = new ArrayList<>();
            int[] loads = new int[MACHINES.size()];
            for (int cost : costs) {
                int machine = remaining % MACHINES.size();
                remaining /= MACHINES.size();
                assignment.add(machine);
                loads[machine] += cost;
            }
            boolean feasible = true;
            int free = 0;
            for (int i = 0; i < loads.length; i++) {
                if (loads[i] >= MACHINES.get(i).capacity()) feasible = false;
                if (loads[i] == 0) free++;
            }
            if (!feasible || free < best) continue;
            if (free > best) { best = free; allocations.clear(); }
            allocations.add(key(assignment));
        }
        return new Optimum(best, allocations);
    }

    private static List<List<Integer>> key(List<Integer> assignment) {
        List<List<Integer>> result = new ArrayList<>();
        int offset = 0;
        for (Service service : SERVICES) {
            result.add(assignment.subList(offset, offset + service.count()).stream().sorted().toList());
            offset += service.count();
        }
        return List.copyOf(result);
    }

    private static List<List<Integer>> allocation(ClaferModel model, int optimum) {
        Map<Id, Clafer> all = new HashMap<>();
        for (Clafer c : model.traverse()) {
            assertNull("Duplicate identity", all.put(c.id(), c));
            if (Set.of("cpu", "machine", "services", "total_free").contains(c.uid())) {
                assertNotNull(c.value());
                assertTrue(c.children().isEmpty());
            } else assertNull(c.value());
        }
        Map<String, List<Clafer>> roots = group(model.topLevel());
        Set<String> names = new HashSet<>();
        MACHINES.forEach(m -> names.add(m.name()));
        SERVICES.forEach(s -> names.add(s.name()));
        names.add("MyTask");
        assertEquals(names, roots.keySet());
        Map<Id, Integer> assignment = new HashMap<>();
        Map<Id, Integer> costs = new HashMap<>();
        List<Integer> ordered = new ArrayList<>();
        for (Service spec : SERVICES) {
            List<Clafer> services = roots.get(spec.name());
            assertEquals(spec.count(), services.size());
            for (Clafer service : services) {
                assertEquals(Set.of("requirements", "machine"), group(service.children()).keySet());
                assertEquals(spec.cpu(), cpu(child(service, "requirements")));
                Clafer reference = child(service, "machine");
                assertTrue(reference.children().isEmpty());
                Clafer target = all.get(((AliasValue) reference.value()).alias());
                assertNotNull(target);
                int machine = -1;
                for (int i = 0; i < MACHINES.size(); i++) if (MACHINES.get(i).name().equals(target.uid())) machine = i;
                assertTrue("Unknown machine", machine >= 0);
                assignment.put(service.id(), machine);
                costs.put(service.id(), spec.cpu());
                ordered.add(machine);
            }
        }
        int free = 0;
        for (int i = 0; i < MACHINES.size(); i++) {
            Machine spec = MACHINES.get(i);
            assertEquals(1, roots.get(spec.name()).size());
            Clafer machine = roots.get(spec.name()).getFirst();
            var children = group(machine.children());
            Set<Id> expected = new HashSet<>();
            int load = 0;
            for (var assigned : assignment.entrySet()) if (assigned.getValue() == i) {
                expected.add(assigned.getKey()); load += costs.get(assigned.getKey());
            }
            Set<Id> targets = new HashSet<>();
            for (Clafer ref : children.getOrDefault("services", List.of())) {
                assertTrue(ref.children().isEmpty());
                assertTrue("Repeated set target", targets.add(((AliasValue) ref.value()).alias()));
            }
            assertEquals("Inverse machine/services references", expected, targets);
            assertEquals(spec.capacity(), cpu(child(machine, "limits")));
            assertEquals(load, cpu(child(machine, "utilization")));
            assertTrue(load < spec.capacity());
            List<Clafer> flags = children.getOrDefault("isFree", List.of());
            assertEquals(expected.isEmpty() ? 1 : 0, flags.size());
            flags.forEach(f -> { assertNull(f.value()); assertTrue(f.children().isEmpty()); });
            free += flags.size();
            Set<String> fields = new HashSet<>(Set.of("limits", "utilization"));
            if (!targets.isEmpty()) fields.add("services");
            if (!flags.isEmpty()) fields.add("isFree");
            assertEquals(fields, children.keySet());
        }
        assertEquals(optimum, free);
        assertEquals(1, roots.get("MyTask").size());
        Clafer task = roots.get("MyTask").getFirst();
        assertEquals(1, task.children().size());
        assertEquals(optimum, integer(child(task, "total_free").value()));
        return key(ordered);
    }

    private static Map<String, List<Clafer>> group(List<Clafer> clafers) {
        Map<String, List<Clafer>> groups = new HashMap<>();
        clafers.forEach(c -> groups.computeIfAbsent(c.uid(), ignored -> new ArrayList<>()).add(c));
        return groups;
    }
    private static Clafer child(Clafer parent, String name) {
        List<Clafer> children = group(parent.children()).get(name);
        assertNotNull(name, children);
        assertEquals(name, 1, children.size());
        return children.getFirst();
    }
    private static int cpu(Clafer container) {
        assertEquals(1, container.children().size());
        Clafer cpu = child(container, "cpu");
        assertTrue(cpu.children().isEmpty());
        return integer(cpu.value());
    }
    private static int integer(Value value) {
        return value instanceof IntValue i ? i.value() : ((BigIntValue) value).value().intValueExact();
    }
    private static Clafer raw(InstanceClafer c) {
        Value value = !c.hasRef() ? null : c.getRef() instanceof InstanceClafer r
                ? new AliasValue(new Id(r.getType().getName(), r.getId())) : new IntValue((Integer) c.getRef());
        return new Clafer(new Id(c.getType().getName(), c.getId()), c.getType().getName(), value,
                Arrays.stream(c.getChildren()).map(WsapConformanceTest::raw).toList());
    }
}
