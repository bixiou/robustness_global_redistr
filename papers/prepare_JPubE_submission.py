"""Build the files to upload to the Journal of Public Economics for one version of the paper.

Usage (from papers/, after compiling the main text and the appendix in build/):
    python3 prepare_JPubE_submission.py support_global_redistr_JPubE_refocused

Creates submission_<name>/ with: manuscript.tex (text, .bbl and appendix labels included),
manuscript.pdf, Figure_1a.pdf, Figure_1b.pdf... (fonts embedded, as the guide for authors
requires; needs Ghostscript), supplementary_appendix.pdf, highlights.txt.
"""
import re, shutil, subprocess, sys
from pathlib import Path

name = sys.argv[1]
root = Path(__file__).resolve().parent
out = root / f"submission_{name}"
shutil.rmtree(out, ignore_errors=True)
out.mkdir()
tex = (root / f"{name}.tex").read_text(encoding="utf8")
tex = re.sub(r"(?m)^[ \t]*%.*\n", "", tex)  # comments (including the TODOs) are not sent

# Figures: one file per image, fonts embedded, numbered as in the paper.
number = 0
def number_figures(env):
    global number
    body = env.group(0)
    if r"\caption" not in body:
        return body
    number += 1
    images = re.findall(r"\\includegraphics(?:\[[^\]]*\])?\{([^}]*)\}", body)
    for i, img in enumerate(images):
        src = next(p for p in (root / img, root / (img + ".pdf"), root / (img + ".png")) if p.is_file())
        new = f"Figure_{number}{chr(97 + i) if len(images) > 1 else ''}{src.suffix.lower()}"
        if src.suffix.lower() == ".pdf":
            subprocess.run(["gs", "-q", "-dNOPAUSE", "-dBATCH", "-sDEVICE=pdfwrite", "-dPDFSETTINGS=/prepress",
                            "-dEmbedAllFonts=true", "-dAutoRotatePages=/None", "-dSubsetFonts=true",
                            f"-sOutputFile={out / new}", str(src)], check=True)
        else:
            shutil.copy(src, out / new)
        body = body.replace("{" + img + "}", "{" + new + "}", 1)
    return body
tex = re.sub(r"\\begin\{(figure\*?|sidewaysfigure)\}.*?\\end\{\1\}", number_figures, tex, flags=re.S)
assert "../figures" not in tex, "a figure was not processed"

for table in set(re.findall(r"\\input\{([^}]*)\}", tex)):
    src = next(p for p in (root / table, root / (table + ".tex")) if p.is_file())
    tex = tex.replace(r"\input{" + table + "}", src.read_text(encoding="utf8"))
bbl = (root / "build" / f"{name}.bbl").read_text(encoding="utf8")
tex, n = re.subn(r"\\bibliography\{[^}]*\}", lambda m: bbl, tex)
assert n == 1
(out / "manuscript.tex").write_text(tex, encoding="utf8")

# Labels of the appendix, read by \externaldocument in the main text.
aux = re.search(r"\\externaldocument(?:\[[^\]]*\])*\{([^}]*)\}", tex).group(1)
shutil.copy(root / "build" / (Path(aux).name + ".aux"), out / (Path(aux).name + ".aux"))
for _ in range(3):
    run = subprocess.run(["pdflatex", "-interaction=nonstopmode", "manuscript.tex"], cwd=out, capture_output=True)
log = (out / "manuscript.log").read_text(encoding="latin1")
problems = re.findall(r"(?m)^!.*|.*(?:Reference|Citation) .* undefined.*", log)
for ext in ("log", "out", "toc", "aux"):
    (out / f"manuscript.{ext}").unlink(missing_ok=True)
shutil.copy(root / "build" / f"{name}_appendix.pdf", out / "supplementary_appendix.pdf")
shutil.copy(root / "highlights_JPubE.txt", out / "highlights.txt")
print(f"{out.name}: {number} figures;", "OK" if not problems else problems)
