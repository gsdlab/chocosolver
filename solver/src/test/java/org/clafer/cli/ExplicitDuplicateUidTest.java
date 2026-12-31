package org.clafer.cli;

import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.io.StringReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicReference;
import joptsimple.OptionSet;
import org.clafer.ast.ToAst;
import org.clafer.frontend.Diagnostic;
import org.clafer.frontend.ExplicitParser;
import org.clafer.frontend.ModelFiles;
import org.clafer.frontend.Names;
import org.clafer.frontend.Scopes;
import org.clafer.frontend.ToIr;
import org.clafer.ig.Repl;
import org.clafer.z3.Z3Backend;
import org.clafer.z3.Z3Options;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;
import static org.junit.Assert.*;

/**
 * Regressions for rejecting duplicate, reserved, built-in type, and apostrophe
 * UIDs in explicit models across {@link ExplicitParser}, {@link ToAst},
 * {@link Z3Cli}, and {@link Z3Backend} (#382).
 */
public class ExplicitDuplicateUidTest {

    private static final String ISSUE_382 = """
            //# OPTIONS --explicit --core
            0..* Dev 1..1 {
              0..* m1 1..1 {}
            }
            0..* Ops 1..1 {
              0..* m1 1..1 {}
            }
            """;

    @Rule
    public final TemporaryFolder tmp = new TemporaryFolder();

    @Test(timeout = 60000)
    public void explicitParserAndToAstReportDuplicateUidOnce() {
        ExplicitParser.Result parsed = ExplicitParser.parse(ISSUE_382);
        assertEquals(List.of("6:8: A clafer named m1 is already declared"),
                parsed.diagnostics().stream().map(Diagnostic::toString).toList());

        ToAst.Result ast = ToAst.parse(ISSUE_382);
        assertEquals(List.of("6:8: A clafer named m1 is already declared"),
                ast.diagnostics().stream().map(Diagnostic::toString).toList());
    }

    @Test(timeout = 60000)
    public void explicitParserAndToAstReportEnumCollisionsCleanly() {
        // Duplicate literal within one enum
        String dupLiteral = """
                //# OPTIONS --explicit
                enum Color = red | red
                """;
        assertEquals(List.of("2:20: A clafer named red is already declared"),
                ExplicitParser.parse(dupLiteral).diagnostics().stream().map(Diagnostic::toString).toList());
        assertEquals(List.of("2:20: A clafer named red is already declared"),
                ToAst.parse(dupLiteral).diagnostics().stream().map(Diagnostic::toString).toList());

        // Duplicate enum names
        String dupEnum = """
                //# OPTIONS --explicit
                enum Color = red
                enum Color = blue
                """;
        assertEquals(List.of("3:6: A clafer named Color is already declared"),
                ExplicitParser.parse(dupEnum).diagnostics().stream().map(Diagnostic::toString).toList());
        assertEquals(List.of("3:6: A clafer named Color is already declared"),
                ToAst.parse(dupEnum).diagnostics().stream().map(Diagnostic::toString).toList());

        // Enum literal colliding with its own enum name
        String selfCollision = """
                //# OPTIONS --explicit
                enum Color = Color | red
                """;
        assertEquals(List.of("2:14: A clafer named Color is already declared"),
                ExplicitParser.parse(selfCollision).diagnostics().stream().map(Diagnostic::toString).toList());
        assertEquals(List.of("2:14: A clafer named Color is already declared"),
                ToAst.parse(selfCollision).diagnostics().stream().map(Diagnostic::toString).toList());

        // Enum then clafer with the same name
        String enumThenClafer = """
                //# OPTIONS --explicit
                enum Color = red
                0..* Color 1..1 {}
                """;
        assertEquals(List.of("3:6: A clafer named Color is already declared"),
                ExplicitParser.parse(enumThenClafer).diagnostics().stream().map(Diagnostic::toString).toList());
        assertEquals(List.of("3:6: A clafer named Color is already declared"),
                ToAst.parse(enumThenClafer).diagnostics().stream().map(Diagnostic::toString).toList());

        // Clafer then enum with the same name (duplicate reported once, even alongside secondary ToAst diagnostic)
        String claferThenEnum = """
                //# OPTIONS --explicit
                0..* Color 1..1 {}
                enum Color = red
                """;
        assertEquals(List.of("3:6: A clafer named Color is already declared"),
                ExplicitParser.parse(claferThenEnum).diagnostics().stream().map(Diagnostic::toString).toList());
        List<String> claferThenEnumAst = ToAst.parse(claferThenEnum).diagnostics().stream()
                .map(Diagnostic::toString).toList();
        assertEquals(1, claferThenEnumAst.stream()
                .filter(d -> d.equals("3:6: A clafer named Color is already declared")).count());
    }

    @Test(timeout = 60000)
    public void z3CliRejectsDuplicateUidInExplicitModels() throws Exception {
        List<String> variants = List.of(
                ISSUE_382,
                // Rich explicit model (without --core)
                """
                //# OPTIONS --explicit
                0..* Dev 1..1 {
                  0..* m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 1..1 {}
                }
                """,
                // Temporal explicit model
                """
                //# OPTIONS --explicit --tl=2
                0..* Dev 1..1 {
                  0..* m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 1..1 {}
                }
                """,
                // Top-level duplicate
                """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {}
                abstract 0..* Dev 0..* {}
                """,
                // Parent and child sharing the same UID
                """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* Dev 0..1 {}
                }
                """,
                // Duplicate enum literal
                """
                //# OPTIONS --explicit
                enum Color = red | red
                """,
                // Duplicate enum name
                """
                //# OPTIONS --explicit
                enum Color = red
                enum Color = blue
                """,
                // Enum literal colliding with own enum name
                """
                //# OPTIONS --explicit
                enum Color = Color | red
                """,
                // Enum literal colliding with clafer
                """
                //# OPTIONS --explicit
                enum Color = red | green
                0..* red 1..1 {}
                """,
                // Clafer then enum with same name
                """
                //# OPTIONS --explicit
                0..* Color 1..1 {}
                enum Color = red
                """,
                // Enum then clafer with same name
                """
                //# OPTIONS --explicit
                enum Color = red
                0..* Color 1..1 {}
                """);

        int idx = 0;
        for (String src : variants) {
            Path file = tmp.newFile("dup_" + (idx++) + ".cfr").toPath();
            Files.writeString(file, src, StandardCharsets.UTF_8);
            OptionSet options = Main.optionParser().parse("--backend=z3", "--file=" + file.toAbsolutePath(), "-n", "1");
            IllegalArgumentException ex = assertThrows("Expected Z3Cli to reject duplicate UID:\n" + src,
                    IllegalArgumentException.class,
                    () -> Z3Cli.run(file.toFile(), options, new PrintStream(new ByteArrayOutputStream())));
            assertTrue("Expected duplicate-declaration message, got: " + ex.getMessage(),
                    ex.getMessage().contains("is already declared"));
        }

        // Also when passed via CLI --explicit without the //# OPTIONS header
        Path noHeader = tmp.newFile("dup_cli_flag.cfr").toPath();
        Files.writeString(noHeader, """
                0..* Dev 1..1 {
                  0..* m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 1..1 {}
                }
                """, StandardCharsets.UTF_8);
        OptionSet flagOpts = Main.optionParser().parse("--backend=z3", "--explicit",
                "--file=" + noHeader.toAbsolutePath(), "-n", "1");
        IllegalArgumentException flagEx = assertThrows(IllegalArgumentException.class,
                () -> Z3Cli.run(noHeader.toFile(), flagOpts, new PrintStream(new ByteArrayOutputStream())));
        assertEquals(noHeader.toAbsolutePath() + ":5:8: A clafer named m1 is already declared", flagEx.getMessage());
    }

    @Test(timeout = 60000)
    public void z3ModesAndAutoHintsRejectDuplicateUids() throws Exception {
        // k-induction
        Path kindFile = tmp.newFile("dup_kind.cfr").toPath();
        Files.writeString(kindFile, """
                //# OPTIONS --explicit --tl=2
                0..* Dev 1..1 {
                  0..* m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 1..1 {}
                }
                assert [ G (some Dev) ]
                """, StandardCharsets.UTF_8);
        OptionSet kindOpts = Main.optionParser().parse("--backend=z3", "-v", "--z3-k-induction=3",
                "--file=" + kindFile.toAbsolutePath());
        IllegalArgumentException kindEx = assertThrows(IllegalArgumentException.class,
                () -> Z3Cli.run(kindFile.toFile(), kindOpts, new PrintStream(new ByteArrayOutputStream())));
        assertEquals(kindFile.toAbsolutePath() + ":6:8: A clafer named m1 is already declared", kindEx.getMessage());

        // model feasibility
        OptionSet feasOpts = Main.optionParser().parse("--backend=z3", "--z3-check-feasibility=3",
                "--file=" + kindFile.toAbsolutePath());
        IllegalArgumentException feasEx = assertThrows(IllegalArgumentException.class,
                () -> Z3Cli.run(kindFile.toFile(), feasOpts, new PrintStream(new ByteArrayOutputStream())));
        assertEquals(kindFile.toAbsolutePath() + ":6:8: A clafer named m1 is already declared", feasEx.getMessage());

        // optimization
        Path optFile = tmp.newFile("dup_opt.cfr").toPath();
        Files.writeString(optFile, """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* m1 -> int 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 -> int 1..1 {}
                }
                << max (Dev.m1.dref) >>
                """, StandardCharsets.UTF_8);
        OptionSet optOpts = Main.optionParser().parse("--backend=z3", "--file=" + optFile.toAbsolutePath(), "-n", "1");
        IllegalArgumentException optEx = assertThrows(IllegalArgumentException.class,
                () -> Z3Cli.run(optFile.toFile(), optOpts, new PrintStream(new ByteArrayOutputStream())));
        assertEquals(optFile.toAbsolutePath() + ":6:8: A clafer named m1 is already declared", optEx.getMessage());

        // --backend auto hints must return false on duplicate explicit models
        Path realDup = tmp.newFile("dup_real.cfr").toPath();
        Files.writeString(realDup, """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* m1 -> real 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 -> real 1..1 {}
                }
                """, StandardCharsets.UTF_8);
        OptionSet autoReal = Main.optionParser().parse("--file=" + realDup.toAbsolutePath());
        assertFalse(Z3Cli.numericHint(realDup.toFile(), autoReal));

        Path bvDup = tmp.newFile("dup_bv.cfr").toPath();
        Files.writeString(bvDup, """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* m1 -> bv8 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 -> bv8 1..1 {}
                }
                """, StandardCharsets.UTF_8);
        OptionSet autoBv = Main.optionParser().parse("--file=" + bvDup.toAbsolutePath());
        assertFalse(Z3Cli.bitVecHint(bvDup.toFile(), autoBv));
    }

    @Test(timeout = 60000)
    public void z3BackendRejectsDuplicateDeclarationsBeforeLoweringWithExactSpan() throws Exception {
        ExplicitParser.Result parsed = ExplicitParser.parse(ISSUE_382);
        ToIr.Result unchecked = new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("Dev", 1L, "Ops", 1L, "m1", 2L), -16, 15, 16, 0)),
                ModelFiles.of("", ISSUE_382), Names.None);
        IllegalArgumentException ex = assertThrows(IllegalArgumentException.class, () -> {
            try (Z3Backend ignored = new Z3Backend(unchecked)) {
                fail("Expected duplicate declaration error");
            }
        });
        assertEquals("6:8: A clafer named m1 is already declared", ex.getMessage());

        // Must fail with duplicate-declaration error before GuardedLowering/IntegerQuantifiers runs
        String maskingCase = """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* m1 -> int 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* m1 -> string 1..1 {}
                }
                [ all x : int | ((x = (Dev.m1.dref)) => (x > 0)) ]
                """;
        ExplicitParser.Result maskedParsed = ExplicitParser.parse(maskingCase);
        ToIr.Result uncheckedMasked = new ToIr.Result(maskedParsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of("Dev", 1L, "Ops", 1L, "m1", 2L), -16, 15, 16, 0)),
                ModelFiles.of("masked.cfr", maskingCase), Names.None);
        IllegalArgumentException maskedEx = assertThrows(IllegalArgumentException.class, () -> {
            try (Z3Backend ignored = new Z3Backend(uncheckedMasked)) {
                fail("Expected duplicate declaration error before IntegerQuantifiers");
            }
        });
        assertEquals("masked.cfr:6:8: A clafer named m1 is already declared", maskedEx.getMessage());

        // Reloading via REPL 'r' after editing a valid model to introduce a duplicate must reject the reload cleanly
        String validSrc = """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* Dev__m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* Ops__m1 1..1 {}
                }
                """;
        AtomicReference<String> currentSrc = new AtomicReference<>(validSrc);
        try (Z3Backend backend = new Z3Backend(() -> {
            String src = currentSrc.get();
            ExplicitParser.Result r = ExplicitParser.parse(src);
            return new ToIr.Result(r.model(), r.diagnostics(), List.of(),
                    Optional.of(new Scopes(Map.of("Dev", 1L, "Ops", 1L, "Dev__m1", 1L, "Ops__m1", 1L), -16, 15, 16, 0)),
                    ModelFiles.of("reload.cfr", src), Names.None);
        }, "reload.cfr", Z3Options.DEFAULT)) {
            assertNotNull(backend.nextInstance());
            currentSrc.set(ISSUE_382);
            Repl.Io io = new Repl.Io(new BufferedReader(new StringReader("")),
                    new PrintStream(new ByteArrayOutputStream()),
                    new PrintStream(new ByteArrayOutputStream()));
            IllegalArgumentException reloadEx = assertThrows(IllegalArgumentException.class,
                    () -> backend.command(io, "r", List.of("r"), null));
            assertEquals("reload.cfr:6:8: A clafer named m1 is already declared", reloadEx.getMessage());
        }
    }

    @Test(timeout = 60000)
    public void explicitModelsRejectBuiltinPrimitivesReservedIdentifiersAndApostrophes() throws Exception {
        // Built-in primitive types shared with ToAst: single deduplicated diagnostic on ToAst.parse
        for (String prim : List.of("int", "integer", "string", "decimal")) {
            String src = "//# OPTIONS --explicit --core\n0..* " + prim + " 1..1 {}\n";
            String expected = "2:6: A clafer named " + prim + " is already declared";
            assertEquals(List.of(expected),
                    ExplicitParser.parse(src).diagnostics().stream().map(Diagnostic::toString).toList());
            assertEquals(List.of(expected),
                    ToAst.parse(src).diagnostics().stream().map(Diagnostic::toString).toList());
            assertZ3CliRejects(src, expected);
            assertDirectZ3BackendRejects(src, prim, expected);
        }

        // Additional Z3 primitive types (real, double, bv<N>) in clafer, enum, and enum literal positions
        for (String prim : List.of("real", "double", "bv1", "bv8", "bv64")) {
            String expected = "A clafer named " + prim + " is already declared";
            for (String src : List.of(
                    "//# OPTIONS --explicit --core\n0..* " + prim + " 1..1 {}\n",
                    "//# OPTIONS --explicit\nenum " + prim + " = a | b\n",
                    "//# OPTIONS --explicit\nenum E = " + prim + " | b\n")) {
                assertFalse("Expected diagnostic for " + prim + " in:\n" + src,
                        ExplicitParser.parse(src).diagnostics().isEmpty());
                assertTrue(ExplicitParser.parse(src).diagnostics().getFirst().toString().contains(expected));
                assertFalse(ToAst.parse(src).diagnostics().isEmpty());
                assertZ3CliRejects(src, expected);
                assertDirectZ3BackendRejects(src, prim, expected);
            }
        }

        // Reserved explicit-IR identifiers (root, this, noclafer)
        for (String reserved : List.of("root", "this", "noclafer")) {
            String expected = "Reserved clafer name '" + reserved + "'; choose another name";
            for (String src : List.of(
                    "//# OPTIONS --explicit --core\n0..* " + reserved + " 0..1 {}\n[some " + reserved + "]\n",
                    "//# OPTIONS --explicit\nenum " + reserved + " = a | b\n",
                    "//# OPTIONS --explicit\nenum E = " + reserved + " | b\n")) {
                assertFalse("Expected diagnostic for " + reserved + " in:\n" + src,
                        ExplicitParser.parse(src).diagnostics().isEmpty());
                assertTrue(ExplicitParser.parse(src).diagnostics().getFirst().toString().contains(expected));
                assertFalse(ToAst.parse(src).diagnostics().isEmpty());
                assertZ3CliRejects(src, expected);
                assertDirectZ3BackendRejects(src, reserved, expected);
            }
        }

        // Apostrophes in explicit clafer and enum literal UIDs
        for (String src : List.of(
                "//# OPTIONS --explicit --core\n0..* m1' 1..1 {}\n",
                "//# OPTIONS --explicit\nenum Color = red' | green\n",
                "//# OPTIONS --explicit\nenum Color' = red | green\n")) {
            List<Diagnostic> diags = ExplicitParser.parse(src).diagnostics();
            assertEquals("Expected single apostrophe diagnostic for:\n" + src, 1, diags.size());
            assertTrue(diags.getFirst().toString(), diags.getFirst().toString().contains("cannot contain an apostrophe"));
            assertFalse(ToAst.parse(src).diagnostics().isEmpty());
            assertZ3CliRejects(src, "cannot contain an apostrophe");
            assertDirectZ3BackendRejects(src, "m1'", "cannot contain an apostrophe");
        }
    }

    @Test(timeout = 60000)
    public void validExplicitModelsIncludingBoolAndSurfaceKeywordsStillSolveOnZ3() throws Exception {
        Path valid = tmp.newFile("unique.cfr").toPath();
        Files.writeString(valid, """
                //# OPTIONS --explicit --core
                0..* Dev 1..1 {
                  0..* Dev__m1 1..1 {}
                }
                0..* Ops 1..1 {
                  0..* Ops__m1 1..1 {}
                }
                0..* bool 1..1 {}
                0..* next 1..1 {}
                """, StandardCharsets.UTF_8);
        OptionSet options = Main.optionParser().parse("--backend=z3", "--json", "--file=" + valid.toAbsolutePath(), "-n", "1");
        ByteArrayOutputStream baos = new ByteArrayOutputStream();
        try (PrintStream ps = new PrintStream(baos, true, StandardCharsets.UTF_8)) {
            assertEquals(0, Z3Cli.run(valid.toFile(), options, ps));
        }
        String out = baos.toString(StandardCharsets.UTF_8);
        assertTrue(out, out.contains("\"declarationUid\":\"Dev__m1\""));
        assertTrue(out, out.contains("\"declarationUid\":\"Ops__m1\""));
        assertTrue(out, out.contains("\"declarationUid\":\"bool\""));
        assertTrue(out, out.contains("\"declarationUid\":\"next\""));
    }

    private void assertZ3CliRejects(String src, String expectedSubstring) throws Exception {
        Path file = tmp.newFile("invalid_" + Math.abs(src.hashCode()) + "_" + System.nanoTime() + ".cfr").toPath();
        Files.writeString(file, src, StandardCharsets.UTF_8);
        OptionSet options = Main.optionParser().parse("--backend=z3", "--file=" + file.toAbsolutePath(), "-n", "1");
        IllegalArgumentException ex = assertThrows("Expected Z3Cli to reject:\n" + src,
                IllegalArgumentException.class,
                () -> Z3Cli.run(file.toFile(), options, new PrintStream(new ByteArrayOutputStream())));
        assertTrue("Expected '" + expectedSubstring + "', got: " + ex.getMessage(),
                ex.getMessage().contains(expectedSubstring));
    }

    private void assertDirectZ3BackendRejects(String src, String uid, String expectedSubstring) {
        ExplicitParser.Result parsed = ExplicitParser.parse(src);
        ToIr.Result unchecked = new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new Scopes(Map.of(uid, 1L), -16, 15, 16, 0)),
                ModelFiles.of("direct.cfr", src), Names.None);
        IllegalArgumentException ex = assertThrows("Expected Z3Backend to reject:\n" + src,
                IllegalArgumentException.class, () -> {
                    try (Z3Backend ignored = new Z3Backend(unchecked)) {
                        fail("Expected rejection for:\n" + src);
                    }
                });
        assertTrue("Expected '" + expectedSubstring + "', got: " + ex.getMessage(),
                ex.getMessage().contains(expectedSubstring));
    }
}
