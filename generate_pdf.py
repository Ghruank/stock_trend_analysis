#!/usr/bin/env python3
"""
generate_pdf.py
Converts SOLARINDS_report.md to a print-ready HTML file.
Open SOLARINDS_report.html in any browser, then Ctrl+P → Save as PDF.

Usage:
    python3 generate_pdf.py
"""

import re
import os
import sys
import base64

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
MD_FILE    = os.path.join(SCRIPT_DIR, "SOLARINDS_report.md")
HTML_FILE  = os.path.join(SCRIPT_DIR, "SOLARINDS_report.html")

# ---------------------------------------------------------------------------
# Embed images as base64 so the PDF is fully self-contained (no broken links)
# ---------------------------------------------------------------------------
def embed_image(path):
    """Return a base64 data URI for the image at path, or empty string if missing."""
    abs_path = os.path.join(SCRIPT_DIR, path)
    if not os.path.isfile(abs_path):
        return None
    ext = os.path.splitext(path)[1].lower().lstrip(".")
    mime = {"png": "image/png", "jpg": "image/jpeg", "jpeg": "image/jpeg"}.get(ext, "image/png")
    with open(abs_path, "rb") as f:
        data = base64.b64encode(f.read()).decode()
    return f"data:{mime};base64,{data}"

# ---------------------------------------------------------------------------
# Markdown → HTML conversion
# ---------------------------------------------------------------------------
def md_to_html(text):
    lines   = text.splitlines()
    output  = []
    i       = 0
    n       = len(lines)

    def inline(s):
        """Apply inline formatting to a string."""
        # Inline code (must come before bold/italic to avoid clashing)
        s = re.sub(r'`([^`]+)`', r'<code>\1</code>', s)
        # Bold + italic ***
        s = re.sub(r'\*\*\*(.+?)\*\*\*', r'<strong><em>\1</em></strong>', s)
        # Bold **
        s = re.sub(r'\*\*(.+?)\*\*', r'<strong>\1</strong>', s)
        # Italic *
        s = re.sub(r'\*([^*\n]+?)\*', r'<em>\1</em>', s)
        # Strikethrough
        s = re.sub(r'~~(.+?)~~', r'<del>\1</del>', s)
        # Image  ![alt](src)
        def replace_img(m):
            alt = m.group(1)
            src = m.group(2)
            uri = embed_image(src)
            if uri:
                return f'<img src="{uri}" alt="{alt}" class="plot-img">'
            return f'<span class="missing-img">[Image not found: {src} — run SOLARINDS_analysis.R first]</span>'
        s = re.sub(r'!\[([^\]]*)\]\(([^)]+)\)', replace_img, s)
        # Link [text](url)
        s = re.sub(r'\[([^\]]+)\]\(([^)]+)\)', r'<a href="\2">\1</a>', s)
        # Unicode arrows / em-dash pass-through (already unicode)
        return s

    def parse_table(start_idx):
        """Parse a markdown table starting at start_idx. Returns (html, end_idx)."""
        tlines = []
        j = start_idx
        while j < n and re.match(r'\s*\|', lines[j]):
            tlines.append(lines[j])
            j += 1
        if len(tlines) < 2:
            return None, start_idx
        # Row 0 = header, row 1 = separator, rest = body
        def parse_row(row):
            cells = [c.strip() for c in row.strip().strip('|').split('|')]
            return cells
        header_cells = parse_row(tlines[0])
        html  = '<table>\n<thead><tr>'
        html += ''.join(f'<th>{inline(c)}</th>' for c in header_cells)
        html += '</tr></thead>\n<tbody>'
        for row in tlines[2:]:
            cells = parse_row(row)
            html += '<tr>' + ''.join(f'<td>{inline(c)}</td>' for c in cells) + '</tr>\n'
        html += '</tbody></table>'
        return html, j

    in_code  = False
    code_buf = []
    code_lang = ""
    in_bq    = False
    bq_buf   = []

    def flush_bq():
        nonlocal in_bq, bq_buf
        if in_bq:
            inner = md_to_html('\n'.join(bq_buf))
            output.append(f'<blockquote>{inner}</blockquote>')
            bq_buf = []
            in_bq  = False

    while i < n:
        line = lines[i]

        # ---- Fenced code block ----
        if line.strip().startswith('```'):
            if not in_code:
                # Flush blockquote if open
                flush_bq()
                code_lang = line.strip()[3:].strip()
                in_code   = True
                code_buf  = []
            else:
                in_code  = False
                code_text = '\n'.join(code_buf)
                # Escape HTML entities inside code
                code_text = code_text.replace('&', '&amp;').replace('<', '&lt;').replace('>', '&gt;')
                cls = f' class="language-{code_lang}"' if code_lang else ''
                output.append(f'<pre><code{cls}>{code_text}</code></pre>')
                code_buf  = []
                code_lang = ""
            i += 1
            continue

        if in_code:
            code_buf.append(line)
            i += 1
            continue

        # ---- Horizontal rule ----
        if re.match(r'^---+\s*$', line):
            flush_bq()
            output.append('<hr>')
            i += 1
            continue

        # ---- ATX Headings ----
        m = re.match(r'^(#{1,6})\s+(.*)', line)
        if m:
            flush_bq()
            level = len(m.group(1))
            text  = inline(m.group(2))
            slug  = re.sub(r'[^a-z0-9-]', '', m.group(2).lower().replace(' ', '-'))
            output.append(f'<h{level} id="{slug}">{text}</h{level}>')
            i += 1
            continue

        # ---- Table ----
        if re.match(r'\s*\|', line):
            flush_bq()
            thtml, i = parse_table(i)
            if thtml:
                output.append(thtml)
            continue

        # ---- Blockquote ----
        if line.startswith('>'):
            in_bq = True
            bq_buf.append(line[1:].lstrip())
            i += 1
            continue
        elif in_bq:
            flush_bq()

        # ---- Unordered list ----
        if re.match(r'^[-*+]\s+', line):
            flush_bq()
            items = []
            while i < n and re.match(r'^[-*+]\s+', lines[i]):
                items.append(f'<li>{inline(lines[i][2:].strip())}</li>')
                i += 1
            output.append('<ul>' + ''.join(items) + '</ul>')
            continue

        # ---- Ordered list ----
        if re.match(r'^\d+\.\s+', line):
            flush_bq()
            items = []
            while i < n and re.match(r'^\d+\.\s+', lines[i]):
                items.append(f'<li>{inline(re.sub(r"^\d+\.\s+", "", lines[i]))}</li>')
                i += 1
            output.append('<ol>' + ''.join(items) + '</ol>')
            continue

        # ---- Blank line ----
        if line.strip() == '':
            flush_bq()
            output.append('')
            i += 1
            continue

        # ---- Normal paragraph ----
        flush_bq()
        output.append(f'<p>{inline(line)}</p>')
        i += 1

    flush_bq()
    return '\n'.join(output)


# ---------------------------------------------------------------------------
# CSS
# ---------------------------------------------------------------------------
CSS = """
:root {
  --accent: #1f4e79;
  --code-bg: #f5f5f5;
  --border: #ccc;
  --page-w: 210mm;
}

* { box-sizing: border-box; margin: 0; padding: 0; }

body {
  font-family: "Segoe UI", "Helvetica Neue", Arial, sans-serif;
  font-size: 11pt;
  line-height: 1.6;
  color: #1a1a1a;
  background: #fff;
  padding: 0;
}

/* ---- Page wrapper ---- */
.page-wrap {
  max-width: 830px;
  margin: 0 auto;
  padding: 20mm 22mm;
}

/* ---- Cover table ---- */
.cover-table { width: 100%; border-collapse: collapse; margin-bottom: 1.5em; }
.cover-table td { padding: 6px 10px; border: 1px solid var(--border); }
.cover-table td:first-child { font-weight: 600; width: 38%; background: #f0f4f8; }

/* ---- Headings ---- */
h1 { font-size: 20pt; color: var(--accent); margin-bottom: 0.3em; }
h2 { font-size: 14pt; color: var(--accent); border-bottom: 2px solid var(--accent);
     padding-bottom: 4px; margin-top: 1.8em; margin-bottom: 0.6em; }
h3 { font-size: 12pt; color: #2c5282; margin-top: 1.3em; margin-bottom: 0.4em; }
h4 { font-size: 11pt; margin-top: 1em; margin-bottom: 0.3em; }

/* ---- Paragraphs & lists ---- */
p  { margin-bottom: 0.7em; text-align: justify; }
ul, ol { margin: 0.4em 0 0.7em 1.8em; }
li { margin-bottom: 0.25em; }

/* ---- Horizontal rule ---- */
hr { border: none; border-top: 1px solid var(--border); margin: 1.5em 0; }

/* ---- Blockquote (used for ARIMA caveat) ---- */
blockquote {
  border-left: 4px solid #e53e3e;
  background: #fff5f5;
  padding: 0.6em 1em;
  margin: 0.8em 0;
  font-style: italic;
}

/* ---- Code ---- */
code {
  font-family: "Consolas", "Fira Mono", "Courier New", monospace;
  font-size: 9pt;
  background: var(--code-bg);
  padding: 1px 4px;
  border-radius: 3px;
}
pre {
  background: var(--code-bg);
  border: 1px solid var(--border);
  border-left: 4px solid var(--accent);
  border-radius: 4px;
  padding: 0.8em 1em;
  overflow-x: auto;
  margin: 0.6em 0 1em 0;
  font-size: 8.5pt;
  line-height: 1.45;
}
pre code {
  background: none;
  padding: 0;
  border-radius: 0;
  font-size: inherit;
}
/* R code gets a teal left border */
pre code.language-r { color: #1a3a1a; }

/* ---- Tables ---- */
table {
  border-collapse: collapse;
  width: 100%;
  margin: 0.6em 0 1em 0;
  font-size: 9.5pt;
}
th {
  background: var(--accent);
  color: #fff;
  padding: 6px 10px;
  text-align: left;
  border: 1px solid #2a5298;
}
td {
  padding: 5px 10px;
  border: 1px solid var(--border);
  vertical-align: top;
}
tr:nth-child(even) td { background: #f7faff; }

/* ---- Images / plots ---- */
.plot-img {
  display: block;
  max-width: 100%;
  height: auto;
  margin: 0.8em auto 0.3em auto;
  border: 1px solid var(--border);
  border-radius: 4px;
}
.missing-img {
  display: block;
  background: #fff8e1;
  border: 1px dashed #f6ad55;
  color: #744210;
  padding: 8px 12px;
  border-radius: 4px;
  font-size: 9pt;
  margin: 0.8em 0;
}

/* ---- Figure captions (alt text shown below image) ---- */
figure { margin: 0.6em 0 1.2em 0; }
figcaption { font-size: 9pt; color: #555; text-align: center; margin-top: 3px; }

/* ---- Table of contents ---- */
.toc { background: #f0f4f8; border: 1px solid var(--border); border-radius: 4px;
       padding: 0.8em 1.2em; margin-bottom: 1.5em; }
.toc h2 { border: none; margin-top: 0; font-size: 12pt; }
.toc ol { margin-left: 1.2em; }
.toc a { color: var(--accent); text-decoration: none; }

/* ---- Print settings ---- */
@media print {
  @page {
    size: A4;
    margin: 18mm 20mm 18mm 20mm;
  }
  body    { font-size: 10pt; }
  .page-wrap { padding: 0; max-width: 100%; }
  h1 { font-size: 18pt; }
  h2 { font-size: 13pt; page-break-before: always; }
  h2:first-of-type { page-break-before: avoid; }
  h3 { page-break-after: avoid; }
  pre, table, .plot-img { page-break-inside: avoid; }
  .plot-img { max-width: 95%; }
  a  { color: inherit; text-decoration: none; }
  hr { margin: 1em 0; }
}
"""

# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------
def main():
    if not os.path.isfile(MD_FILE):
        print(f"ERROR: {MD_FILE} not found.", file=sys.stderr)
        sys.exit(1)

    with open(MD_FILE, encoding="utf-8") as f:
        md_text = f.read()

    # Check how many plot images exist
    plot_dir = os.path.join(SCRIPT_DIR, "plots")
    expected_plots = [
        "B1_adjusted_close.png", "B2_monthly_returns_hist.png",
        "B3_monthly_volume.png", "B4_yearwise_boxplot.png",
        "C1_moving_averages.png", "C2_bollinger_bands.png", "C3_rsi.png",
        "D1_rolling_volatility.png", "D2_drawdown.png",
        "E2_arima_forecast.png", "E2_residuals.png", "E2_acf_residuals.png",
    ]
    found   = sum(1 for p in expected_plots if os.path.isfile(os.path.join(plot_dir, p)))
    missing = len(expected_plots) - found

    warning_html = ""
    if missing > 0:
        warning_html = f"""
<div style="background:#fff3cd;border:1px solid #ffc107;border-radius:4px;
            padding:8px 14px;margin-bottom:14px;font-size:9pt;
            display:block;" class="no-print">
  <strong>&#9888; {missing} of {len(expected_plots)} plot images not found.</strong>
  Run <code>Rscript SOLARINDS_analysis.R</code> first, then re-run <code>python3 generate_pdf.py</code>.
</div>
"""

    body_html = md_to_html(md_text)

    html = f"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<title>Stock Trend Analysis — Solar Industries India Ltd (SOLARINDS)</title>
<style>
{CSS}
</style>
</head>
<body>
<div class="page-wrap">

{warning_html}{body_html}

</div>
</body>
</html>
"""

    with open(HTML_FILE, "w", encoding="utf-8") as f:
        f.write(html)

    print(f"HTML report generated: {HTML_FILE}")
    print(f"  Plots embedded: {found}/{len(expected_plots)}")
    if missing > 0:
        print(f"  Missing plots:  {missing} (run SOLARINDS_analysis.R first)")
    print()
    print("Next step:")
    print(f"  1. Open {HTML_FILE} in Chrome / Firefox")
    print("  2. Press Ctrl+P → Save as PDF → A4 → Save")
    print("     (Enable 'Background graphics' for coloured code blocks)")


if __name__ == "__main__":
    main()
