"""Merge the manuscript and its online appendix into one PDF where the links between them work.

Usage (from papers/, after compiling both in build/):
    python3 merge_JPubE.py support_global_redistr_JPubE

Creates <name>_merged.pdf. The pages are unchanged; each internal link is redirected to the page and position
of its target. Needs pypdf. In each PDF, a target located in the other one does not exist: pdfTeX says so in the log.
"""
import re, sys
from pathlib import Path
from pypdf import PdfReader, PdfWriter
from pypdf.generic import ArrayObject, DictionaryObject, Fit, NameObject, NullObject, NumberObject

name = sys.argv[1]
root = Path(__file__).resolve().parent
docs = [name, f"{name}_appendix"]
readers = [PdfReader(root / "build" / f"{d}.pdf") for d in docs]
missing = [set(re.findall(r"name\{([^}]*)\}\s*has been referenced but does not exist",
                          re.sub(r"(?<=.{79})\n", "", (root / "build" / f"{d}.log").read_text(encoding="latin1")))) for d in docs]
targets = [{k: v for k, v in r.named_destinations.items() if k not in m} for r, m in zip(readers, missing)]
offset = [0, len(readers[0].pages)]

writer = PdfWriter()
for r in readers:
    for page in r.pages:
        writer.add_page(page)

def position(doc, dest):
    """Page (in the merged file) and position of a target."""
    page = offset[doc] + readers[doc].get_destination_page_number(dest)
    return page, [dest.get(k, NullObject()) for k in ("/Left", "/Top")]

count = {"within": 0, "manuscript to appendix": 0, "appendix to manuscript": 0}
for i, page in enumerate(writer.pages):
    doc = int(i >= offset[1])
    for annot in page.get("/Annots") or []:
        annot = annot.get_object()
        action = annot["/A"].get_object() if "/A" in annot else {}
        if annot.get("/Subtype") != "/Link" or action.get("/S") != "/GoTo":
            continue
        target = str(action["/D"])
        there = doc if target in targets[doc] else 1 - doc
        p, (left, top) = position(there, targets[there][target])  # fails if the target is in neither file
        annot[NameObject("/A")] = DictionaryObject({NameObject("/S"): NameObject("/GoTo"), NameObject("/D"): ArrayObject(
            [writer.pages[p].indirect_reference, NameObject("/XYZ"), left, top, NullObject()])})
        count["within" if there == doc else ("manuscript to appendix", "appendix to manuscript")[doc]] += 1

def bookmarks(doc, items, parent):
    last = parent
    for item in items:
        if isinstance(item, list):
            bookmarks(doc, item, last)
        else:
            p, (left, top) = position(doc, item)
            last = writer.add_outline_item(item.title, p, parent=parent, fit=Fit.xyz(left=left, top=top))
bookmarks(0, readers[0].outline, None)
bookmarks(1, readers[1].outline, writer.add_outline_item("Online Appendix", offset[1]))
writer.set_page_label(0, offset[1] - 1, style="/D")
writer.set_page_label(offset[1], len(writer.pages) - 1, style="/D", prefix="App. ")
writer.add_metadata({"/Title": "Public Acceptance of International Redistribution in High-Income Countries (with online appendix)", "/Author": "Adrien Fabre"})
writer.write(root / f"{name}_merged.pdf")
print(f"{name}_merged.pdf: {len(writer.pages)} pages; links:", count)
