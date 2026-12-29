import importlib.util
from pathlib import Path
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("capture_pages", ROOT / "scripts/build_pages_demo.py")
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)


class SourcePins(unittest.TestCase):
    def test_reviewed_examples_fail_closed_on_mutation(self):
        source = module.reviewed_sources(ROOT)
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for name, text in source.items():
                path = root / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(text)
            (root / "examples/fib.gl").write_text("let unexpected = 1")
            with self.assertRaisesRegex(ValueError, "Reviewed public source changed"):
                module.reviewed_sources(root)
