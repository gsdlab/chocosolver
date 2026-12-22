import tempfile
import unittest
from pathlib import Path
from compare import instances, read


def dump(*bodies, kind="Instance"):
    return "".join(f"=== {kind} {i} Begin ===\n{body}\n--- {kind} {i} End ---\n"
                   for i, body in enumerate(bodies, 1))


class InstanceComparisonTest(unittest.TestCase):
    def test_enumeration_and_sibling_order_do_not_matter(self):
        self.assertEqual(instances(dump("A\n  b\n  a", "C"), 2),
                         instances(dump("C", "A\n  a\n  b"), 2))

    def test_equal_counts_do_not_hide_changed_solutions(self):
        self.assertNotEqual(instances(dump("x = 1", "x = 2"), 2),
                            instances(dump("x = 1", "x = 3"), 2))

    def test_identity_and_parent_structure_are_preserved(self):
        for changed in ["A$0\n  r -> A$0", "A$0\nr -> A$1"]:
            self.assertNotEqual(instances(dump("A$0\n  r -> A$1"), 1),
                                instances(dump(changed), 1))

    def test_duplicates_are_a_set_and_empty_instance_is_not_unsat(self):
        self.assertEqual(instances(dump("A", "A"), 2), instances(dump("A"), 1))
        self.assertNotEqual(instances(dump(""), 1), instances("", 0))

    def test_truncation_and_invalid_structure_fail(self):
        for text, count in [
            ("=== Instance 1 Begin ===\nA", 1),
            (dump("A"), 2),  # even truncation exactly between complete blocks
            (dump("A").replace("End", "Begin"), 1),
            (dump("A").replace("Instance 1 End", "Instance 2 End"), 1),
            (dump("A").replace("Instance 1", "Instance 2"), 1),
            (dump("A\n   b"), 1), (dump("A\n    b"), 1),
            (dump("\tA"), 1), ("solver failed\n", 0),
            (dump("A", kind="Counterexample"), 1),
            (dump("A") + "--- Instance 2 End ---\n", 1),
            (dump("=== broken marker"), 1),
        ]:
            with self.subTest(text=text), self.assertRaises(ValueError):
                instances(text, count)

    def test_counterexamples_are_supported_explicitly(self):
        self.assertEqual(frozenset({"A"}), instances(dump("A", kind="Counterexample"), 1, "Counterexample"))

    def test_missing_file_is_not_unsat(self):
        with tempfile.TemporaryDirectory() as directory:
            with self.assertRaises(FileNotFoundError):
                read(Path(directory) / "missing", 0)


if __name__ == "__main__":
    unittest.main()
