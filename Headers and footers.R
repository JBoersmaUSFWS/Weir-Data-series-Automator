git --version
add_alt_text_and_header_footer <- function(rmd_path, docx_path, output_path,
                                           header_text = NULL,
                                           footer_text = "Page ") {
  library(reticulate)
  
  # --- Step 1: Extract fig.alt text from Rmd ---
  rmd_lines <- readLines(rmd_path, warn = FALSE)
  alt_texts <- character()
  for (line in rmd_lines) {
    if (grepl("^```\\{r", line)) {
      alt_match <- regmatches(line, regexpr("fig\\.alt\\s*=\\s*['\"](.*?)['\"]", line))
      if (length(alt_match) > 0) {
        alt_text <- sub(".*fig\\.alt\\s*=\\s*['\"](.*?)['\"].*", "\\1", alt_match)
        alt_texts <- c(alt_texts, trimws(alt_text))
      }
    }
  }
  
  if (length(alt_texts) == 0) {
    warning("⚠️ No fig.alt values found in the Rmd file.")
  } else if (length(alt_texts) == 1) {
    alt_texts <- rep(alt_texts, 100)  # repeat to match all images if needed
  }
  
  # --- Step 2: Python logic ---
  py_run_string("
from docx import Document
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Pt, RGBColor
from docx.enum.text import WD_BREAK, WD_PARAGRAPH_ALIGNMENT

def remove_all_sdt_nodes(element):
    sdt_nodes = element.xpath('.//w:sdt')
    while sdt_nodes:
        for sdt in sdt_nodes:
            sdt.getparent().remove(sdt)
        sdt_nodes = element.xpath('.//w:sdt')

def clear_all_paragraphs(part):
    paras = list(part.paragraphs)
    for p in paras:
        p._element.getparent().remove(p._element)

def insert_section_break_before_anchor(doc, anchor_text):
    for p in doc.paragraphs:
        if anchor_text in p.text:
            p_pr = p._p.get_or_add_pPr()
            sectPr = OxmlElement('w:sectPr')
            type_el = OxmlElement('w:type')
            type_el.set(qn('w:val'), 'nextPage')
            sectPr.append(type_el)
            p_pr.append(sectPr)
            print(f'[Python] ✅ Section break inserted before: \"{anchor_text}\"')
            return True
    print(f'[Python] ⚠️ Anchor text \"{anchor_text}\" not found; no section break inserted.')
    return False

def add_alt_text_with_diagnostics(doc, alt_texts):
    alt_index = 0
    for i, shape in enumerate(doc.inline_shapes):
        try:
            # Try cNvPr descr
            cNvPr_descr = ''
            docPr_descr = ''
            try:
                cNvPr = shape._inline.graphic.graphicData.pic.nvPicPr.cNvPr
                cNvPr_descr = cNvPr.get('descr', '')
            except Exception:
                cNvPr_descr = '[no cNvPr descr]'
            try:
                docPr = shape._inline.docPr
                docPr_descr = docPr.get('descr', '')
            except Exception:
                docPr_descr = '[no docPr descr]'
            
            print(f'[Python] Image {i} existing alt text - cNvPr: \"{cNvPr_descr}\", docPr: \"{docPr_descr}\"')

            if alt_index < len(alt_texts):
                new_alt = alt_texts[alt_index]
                if 'cNvPr' in locals():
                    try:
                        cNvPr.set('descr', new_alt)
                        print(f'[Python] Image {i} set cNvPr descr to \"{new_alt}\"')
                    except Exception as e:
                        print(f'[Python] ERROR setting cNvPr descr on image {i}: {e}')
                if 'docPr' in locals():
                    try:
                        docPr.set('descr', new_alt)
                        print(f'[Python] Image {i} set docPr descr to \"{new_alt}\"')
                    except Exception as e:
                        print(f'[Python] ERROR setting docPr descr on image {i}: {e}')
                alt_index += 1
            else:
                print(f'[Python] No more alt texts to set; skipping image {i}')
        except Exception as e:
            print(f'[Python] Unexpected error on image {i}: {e}')

def add_alt_text_and_headers(docx_path, output_path, alt_texts, header_text, footer_text):
    doc = Document(docx_path)

    print(f'[Python] Sections before: {len(doc.sections)}')
    inserted = insert_section_break_before_anchor(doc, 'federal government')
    print(f'[Python] Sections after insert: {len(doc.sections)}')

    # Set alt text on images
    add_alt_text_with_diagnostics(doc, alt_texts)

    if len(doc.sections) >= 2:
        section = doc.sections[1]
        print('[Python] Modifying section 2:')

        section.header.is_linked_to_previous = False
        section.footer.is_linked_to_previous = False
        # <-- HERE is the fix: enable different first page header/footer
        section.different_first_page_header_footer = True

        # Clear existing header/footer content on all three headers/footers:
        remove_all_sdt_nodes(section.first_page_header._element)
        clear_all_paragraphs(section.first_page_header)
        remove_all_sdt_nodes(section.first_page_footer._element)
        clear_all_paragraphs(section.first_page_footer)
        remove_all_sdt_nodes(section.header._element)
        clear_all_paragraphs(section.header)
        remove_all_sdt_nodes(section.footer._element)
        clear_all_paragraphs(section.footer)

        # Add italicized header on first page of section 2
        hdr_fp = section.first_page_header
        remove_all_sdt_nodes(hdr_fp._element)
        clear_all_paragraphs(hdr_fp)
        para_fp = hdr_fp.add_paragraph()
        para_fp.alignment = WD_PARAGRAPH_ALIGNMENT.LEFT
        run_fp = para_fp.add_run(header_text)
        run_fp.font.size = Pt(10)
        run_fp.font.name = 'Times New Roman'
        run_fp.italic = True
        run_fp.font.color.rgb = RGBColor(0, 0, 0)
        run_fp.font.hidden = False
        print('[Python] Header added (italic) on first page of section 2.')

        # Also add the same header on pages 2+ of section 2
        hdr = section.header
        remove_all_sdt_nodes(hdr._element)
        clear_all_paragraphs(hdr)
        para = hdr.add_paragraph()
        para.alignment = WD_PARAGRAPH_ALIGNMENT.LEFT
        run = para.add_run(header_text)
        run.font.size = Pt(10)
        run.font.name = 'Times New Roman'
        run.italic = True
        run.font.color.rgb = RGBColor(0, 0, 0)
        run.font.hidden = False
        print('[Python] Header added (italic) on pages 2+ of section 2.')
        # Leave first_page_footer empty to suppress page number on first page

        # Add centered footer with page number on main footer (page 2+)
        ftr = section.footer
        para = ftr.add_paragraph()
        para.alignment = WD_PARAGRAPH_ALIGNMENT.CENTER
        run = para.add_run()
        run.text = footer_text + ' '
        run.font.size = Pt(10)
        run.font.name = 'Times New Roman'
        run.font.color.rgb = RGBColor(0, 0, 0)
        run.font.hidden = False

        fldChar1 = OxmlElement('w:fldChar')
        fldChar1.set(qn('w:fldCharType'), 'begin')

        instrText = OxmlElement('w:instrText')
        instrText.set(qn('xml:space'), 'preserve')
        # Page number field, restarting at 1 for section, showing Arabic numerals
        instrText.text = 'PAGE  \\* Arabic  \\* MERGEFORMAT'

        fldChar2 = OxmlElement('w:fldChar')
        fldChar2.set(qn('w:fldCharType'), 'end')

        run._r.append(fldChar1)
        run._r.append(instrText)
        run._r.append(fldChar2)

        # Restart page numbering at 1 for this section
        sectPr = section._sectPr
        pgNumType = sectPr.find(qn('w:pgNumType'))
        if pgNumType is None:
            pgNumType = OxmlElement('w:pgNumType')
            sectPr.append(pgNumType)
        pgNumType.set(qn('w:start'), '1')

        print('[Python] Footer with centered page number added (starting at 1 on page 2+).')

    else:
        print('[Python] ⚠️ Section 2 not found even after insert.')

    doc.save(output_path)
    print('[Python] ✅ Document saved:', output_path)
  ")
  
  # --- Step 3: Call Python function ---
  py$add_alt_text_and_headers(
    docx_path = docx_path,
    output_path = output_path,
    alt_texts = alt_texts,
    header_text = header_text,
    footer_text = footer_text
  )
  
  message("✅ Final doc saved: ", output_path)
}
add_alt_text_and_header_footer(
  rmd_path = "Data series template.Rmd",
  docx_path = "Data-series-template.docx",
  output_path = "report_final.docx",
  header_text = paste0(
    "Alaska Fisheries Data Series Number ", 
    format(Sys.Date(), "%Y"), "-xx ",
    format(Sys.Date(), "%B %Y"), "\nU.S. Fish and Wildlife Service"
  ),
  footer_text = ""
)

