package org.clafer.frontend;

import java.math.BigInteger;
import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;
import static org.junit.Assert.*;

public class BitVecFrontendTest {

    @Test
    public void bitVecTypeNameParsingAndFormatting() {
        assertTrue(BitVec.isTypeName("bv1"));
        assertTrue(BitVec.isTypeName("bv8"));
        assertTrue(BitVec.isTypeName("bv16"));
        assertTrue(BitVec.isTypeName("bv32"));
        assertTrue(BitVec.isTypeName("bv64"));
        assertTrue(BitVec.isTypeName("bv65"));
        assertTrue(BitVec.isTypeName("bv128"));
        assertFalse(BitVec.isTypeName("bv"));
        assertFalse(BitVec.isTypeName("bv0"));
        assertFalse(BitVec.isTypeName("bv08"));
        assertFalse(BitVec.isTypeName("bv-8"));
        assertFalse(BitVec.isTypeName("bv65537"));
        assertEquals("0x0a", BitVec.formatHex(BigInteger.TEN, 8));
        assertEquals("0xff", BitVec.formatHex(BigInteger.valueOf(-1), 8));
        assertEquals("0x00000000499602d2", BitVec.formatHex(BigInteger.valueOf(1234567890L), 64));
        assertTrue(BitVec.fits(BigInteger.valueOf(-128), 8));
        assertTrue(BitVec.fits(BigInteger.valueOf(255), 8));
        assertFalse(BitVec.fits(BigInteger.valueOf(256), 8));
        assertFalse(BitVec.fits(BigInteger.valueOf(-129), 8));
    }

    @Test
    public void lexerAndParserPrecedenceAndGoalDisambiguation() {
        String source = """
                x -> bv32
                y -> bv32
                [ (x - 0x0101_0101) & ~x & 0x8080_8080 = 0 ]
                [ x - 0x01010101 & ~x & 0x80808080 = 0 ]
                [ (x & y) + ((x ^ y) >>> 1) = (x | y) - ((x ^ y) >> 1) ]
                [ (x << 2 | y) = 0b1010_0101 ]
                [ let m = x & 0xF in rotr(x, m) = rotl(x, 32 - m) ]
                << minimize x >>
                << maximize (x >>> 1) >>
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());

        // Verify exact explicit IR round-trip via ExplicitPrinter -> ExplicitParser
        String printed = ExplicitPrinter.print(res.model(), false);
        ExplicitParser.Result reparsed = ExplicitParser.parse(printed);
        assertEquals(reparsed.diagnostics().toString(), List.of(), reparsed.diagnostics());
        assertEquals(printed, ExplicitPrinter.print(reparsed.model(), false));
    }

    @Test
    public void quantifierPipeAndDeprecatedAmpersandRemainUnambiguous() {
        String source = """
                abstract Item
                  v -> bv8
                a : Item
                b : Item
                [ all i : Item | i.v | 0x01 = 0xFF ]
                [ some a & Item ]
                [ a & Item = a ]
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
    }

    @Test
    public void largeUnsigned64BitAnd128BitLiteralsCompileCleanly() {
        String source = """
                a -> bv64 = 0x961C69FF0AEFD7E4
                b -> bv64 = 10816636949158156260
                c -> bv64 = -0x8000000000000000
                w -> bv128 = zext(a, 128) * zext(b, 128)
                [ a = b ]
                [ extract(w, 63, 0) = a * b ]
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
        String printed = ExplicitPrinter.print(res.model(), false);
        assertTrue(printed, printed.contains("bv64(0x961c69ff0aefd7e4)"));
        assertTrue(printed, printed.contains("bv64(0x8000000000000000)"));
        ExplicitParser.Result reparsed = ExplicitParser.parse(printed);
        assertEquals(reparsed.diagnostics().toString(), List.of(), reparsed.diagnostics());
    }

    @Test
    public void allBitVecOperationsTypeCheck() {
        String source = """
                a -> bv32
                b -> bv32
                n -> int
                [ bvand(a, b) = (a & b) ]
                [ bvor(a, b) = (a | b) ]
                [ bvxor(a, b) = (a ^ b) ]
                [ bvnot(a) = ~a ]
                [ shl(a, 3) = (a << 3) ]
                [ lshr(a, 3) = (a >>> 3) ]
                [ ashr(a, 3) = (a >> 3) ]
                [ udiv(a, b) = a / b ]
                [ urem(a, b) = a % b ]
                [ sdiv(a, b) != srem(a, b) ]
                [ ult(a, b) <=> a < b ]
                [ ule(a, b) <=> a <= b ]
                [ ugt(a, b) <=> a > b ]
                [ uge(a, b) <=> a >= b ]
                [ slt(a, b) || sle(a, b) || sgt(a, b) || sge(a, b) ]
                [ zext(a, 64) = bvconcat(bv32(0), a) ]
                [ sext(a, 64) != zext(a, 64) ]
                [ bvconcat(bv8(0x12), bv8(0x34), bv8(0x56), bv8(0x78)) = 0x12345678 ]
                [ extract(a, 15, 0) = bv16(0xABCD) ]
                [ toUInt(a) >= 0 && toSInt(a) = n ]
                [ bv32(n) = a ]
                [ a in 0x01, 0x02, 0x03 ]
                [ (if a = 0 then a else 1) = 1 ]
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
    }

    @Test
    public void typeErrorsProduceClearDiagnostics() {
        // Width mismatch
        ToIr.Result mismatch = ToIr.toIr("a -> bv8\nb -> bv16\n[ a + b = 0 ]\n");
        assertFalse(mismatch.messages().isEmpty());
        assertTrue(mismatch.messages().toString(), mismatch.messages().getFirst().contains("width mismatch"));

        // Mixing bv and symbolic integer
        ToIr.Result mixed = ToIr.toIr("a -> bv32\nn -> int\n[ a + n = 0 ]\n");
        assertFalse(mixed.messages().isEmpty());
        assertTrue(mixed.messages().toString(), mixed.messages().getFirst().contains("Cannot mix bitvector bv32 with integer"));

        // Out of range literal
        ToIr.Result overflow = ToIr.toIr("a -> bv8\n[ a = 256 ]\n");
        assertFalse(overflow.messages().isEmpty());
        assertTrue(overflow.messages().toString(), overflow.messages().getFirst().contains("does not fit in bv8"));

        ToIr.Result underflow = ToIr.toIr("a -> bv8\n[ a = -129 ]\n");
        assertFalse(underflow.messages().isEmpty());
        assertTrue(underflow.messages().toString(), underflow.messages().getFirst().contains("does not fit in bv8"));

        // Invalid extract bounds
        ToIr.Result badExtract = ToIr.toIr("a -> bv8\n[ extract(a, 8, 0) = 0 ]\n");
        assertFalse(badExtract.messages().isEmpty());
        assertTrue(badExtract.messages().toString(), badExtract.messages().getFirst().contains("out of bounds"));

        // Shrinking zext
        ToIr.Result badZext = ToIr.toIr("a -> bv32\n[ zext(a, 16) = 0 ]\n");
        assertFalse(badZext.messages().isEmpty());
        assertTrue(badZext.messages().toString(), badZext.messages().getFirst().contains("extract"));

        // Untyped literal in bvconcat
        ToIr.Result badConcat = ToIr.toIr("a -> bv8\n[ bvconcat(a, 1) = 0 ]\n");
        assertFalse(badConcat.messages().isEmpty());
        assertTrue(badConcat.messages().toString(), badConcat.messages().getFirst().contains("explicit bitvector types"));

        // Reserved primitive type name as clafer name
        ToIr.Result badName = ToIr.toIr("bv32\n");
        assertFalse(badName.messages().isEmpty());
        assertTrue(badName.messages().toString(), badName.messages().getFirst().contains("keywords as names"));
    }

    @Test
    public void alloyReportsCleanUnsupportedDiagnostic() {
        ToIr.Result res = ToIr.toIr("x -> bv32\n[ x = 0x1234 ]\n");
        assertEquals(List.of(), res.messages());
        AlloyGenerator.UnsupportedModel err = assertThrows(AlloyGenerator.UnsupportedModel.class,
                () -> AlloyGenerator.translate(res.model(), res.scopes().orElseThrow().clafers(), 10, List.of()));
        assertTrue(err.getMessage(), err.getMessage().contains("bv32") && err.getMessage().contains("--backend z3"));
    }

    @Test
    public void htmlAndModelJsonRenderBitVectors() {
        String source = "x -> bv64 = 0x1234\n[ rotl(x, 4) = ~x ]\n";
        ModelFiles files = ModelFiles.of("bv.cfr", source);
        ToIr.ResolvedModel[] captured = new ToIr.ResolvedModel[1];
        ToIr.Result res = ToIr.toIr(files, ToIr.LetMode.CAPTURE, m -> captured[0] = m);
        assertEquals(List.of(), res.messages());
        assertNotNull(captured[0]);
        String html = HtmlGenerator.render(res, true);
        assertTrue(html, html.contains("bv64") && html.contains("rotl"));
        String json = ModelJson.generate(captured[0], files, false);
        assertTrue(json, json.contains("bv64") && json.contains("0x0000000000001234"));
    }
}
