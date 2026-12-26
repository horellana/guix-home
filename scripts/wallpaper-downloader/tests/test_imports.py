"""El descargador y el revisor no cargan las dependencias del clasificador."""

import subprocess
import sys
from pathlib import Path

PACKAGE_ROOT = Path(__file__).resolve().parent.parent

# solo un proceso limpio lo demuestra: en el de pytest ya estan cargadas
CHECK = """
import sys
import wallpaper_downloader.main
import wallpaper_downloader.review
heavy = ("numpy", "PIL", "sklearn", "onnxruntime",
         "wallpaper_downloader.embedding", "wallpaper_downloader.classify")
print(",".join(name for name in heavy if name in sys.modules))
"""


def test_downloader_and_reviewer_start_without_the_classifier_dependencies():
    result = subprocess.run([sys.executable, "-c", CHECK], cwd=PACKAGE_ROOT,
                            capture_output=True, text=True, timeout=30)

    assert result.returncode == 0, result.stderr
    assert result.stdout.strip() == ""
