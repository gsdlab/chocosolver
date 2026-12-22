import tempfile
import unittest
from pathlib import Path
from smoke import packaged_solver


class PackagedSolverTest(unittest.TestCase):
    def test_version_independent_discovery_rejects_missing_or_ambiguous_builds(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            target = root / "solver/target"
            target.mkdir(parents=True)
            with self.assertRaises(ValueError):
                packaged_solver(root)
            (target / "clafersg-0.6.2.jar").touch()
            packaged = target / "clafersg-0.6.2-jar-with-dependencies.jar"
            packaged.touch()
            self.assertEqual(packaged, packaged_solver(root))
            (target / "clafersg-0.6.3-jar-with-dependencies.jar").touch()
            with self.assertRaises(ValueError):
                packaged_solver(root)


if __name__ == "__main__":
    unittest.main()
