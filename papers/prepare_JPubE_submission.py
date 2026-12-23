"""Build the files to upload to the Journal of Public Economics for one version of the paper.

Usage (from papers/, after compiling the main text and the appendix in build/):
    python3 prepare_JPubE_submission.py support_global_redistr_JPubE

Creates submission_<name>/ and submission_<name>.zip (flat, no subfolder) with: cover_letter.docx,
manuscript.tex (no comment; tables, references and appendix numbers included), manuscript.pdf, Figure_1a.pdf, Figure_1b.pdf... (fonts embedded, as the guide for authors
requires; needs Ghostscript), supplementary_appendix.pdf, highlights.txt.
"""
import re, shutil, subprocess, sys, zipfile
from pathlib import Path

name = sys.argv[1]
root = Path(__file__).resolve().parent
out = root / f"submission_{name}"
shutil.rmtree(out, ignore_errors=True)
out.mkdir()

def strip_comments(text):
    """Comments (including the TODOs, also at the end of a line) are not sent."""
    lines = []
    for line in text.split("\n"):
        comment = next((m.start() for m in re.finditer(r"\\.|%", line) if m.group() == "%"
                        and not re.search(r"https?:[^\s{}]*$", line[:m.start()])), None)
        if comment is None:
            lines.append(line)
        elif line[:comment].strip():  # a comment right after a character also cancels the line break
            lines.append(line[:comment].rstrip() + ("" if line[comment - 1].isspace() else "%"))
    return "\n".join(lines)
tex = strip_comments((root / f"{name}.tex").read_text(encoding="utf8"))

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
    tex = tex.replace(r"\input{" + table + "}", strip_comments(src.read_text(encoding="utf8")))
bbl = (root / "build" / f"{name}.bbl").read_text(encoding="utf8")
tex, n = re.subn(r"\\bibliography\{[^}]*\}", lambda m: bbl, tex)
assert n == 1

# Numbers of the appendix sections, figures and tables: written in the text, so that the manuscript compiles alone.
appendix = dict(re.findall(r"\\newlabel\{([^}]*)\}\{\{((?:[^{}]|\{[^{}]*\})*)\}",
                           (root / "build" / f"{name}_appendix.aux").read_text(encoding="utf8")))
own = set(re.findall(r"\\label\{([^}]*)\}", tex))
def static_ref(m):
    if m.group(1) in own:
        return m.group(0)
    return re.sub(r"\\(?:relax|M@TitleReference)\s*", "", appendix[m.group(1)]).strip("{} ")
tex = re.sub(r"\\ref\{([^}]*)\}", static_ref, tex)
tex = re.sub(r"(?m)^.*\\externaldocument.*\n", "", tex)
tex = re.sub(r"(?m)^\\usepackage\{(?:xr|hwemoji)\}\n", "", tex)  # not needed in the manuscript
(out / "manuscript.tex").write_text(tex, encoding="utf8")

for _ in range(3):
    run = subprocess.run(["pdflatex", "-interaction=nonstopmode", "manuscript.tex"], cwd=out, capture_output=True)
log = (out / "manuscript.log").read_text(encoding="latin1")
problems = re.findall(r"(?m)^!.*|.*(?:Reference|Citation) .* undefined.*", log)
for ext in ("log", "out", "toc", "aux"):
    (out / f"manuscript.{ext}").unlink(missing_ok=True)
shutil.copy(root / "build" / f"{name}_appendix.pdf", out / "supplementary_appendix.pdf")
shutil.copy(root / "highlights_JPubE.txt", out / "highlights.txt")
shutil.copy(root / "cover_letter_JPubE.docx", out / "cover_letter.docx")
with zipfile.ZipFile(root / f"{out.name}.zip", "w", zipfile.ZIP_DEFLATED) as z:
    for f in sorted(out.iterdir()):
        z.write(f, f.name)
print(f"{out.name}: {number} figures;", "OK" if not problems else problems)
