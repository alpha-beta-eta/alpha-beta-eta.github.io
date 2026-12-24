#lang racket
(provide styles.css)
(define styles.css
  '(("@font-face"
     (font-family "NewCM")
     (src "url('fonts/NewCM10-Book.woff2') format('woff2')")
     (font-weight "400"))
    ("@font-face"
     (font-family "NewCM")
     (src "url('fonts/NewCM10-Bold.woff2') format('woff2')")
     (font-weight "700"))
    ("@font-face"
     (font-family "NewCMMath")
     (src "url('fonts/NewCMMath-Book.woff2') format('woff2')")
     (font-weight "400"))
    ("@font-face"
     (font-family "NewCMMath")
     (src "url('fonts/NewCMMath-Bold.woff2') format('woff2')")
     (font-weight "700"))
    ("@font-face"
     (font-family "JBMono")
     (src "url('fonts/JetBrainsMono-Light.woff2') format('woff2')"))
    ("@font-face"
     (font-family "SHSerif")
     (src "url('fonts/SourceHanSerifCN-VF-subset.woff2') format('woff2')")
     (font-weight "250 900"))
    ("@font-face"
     (font-family "Iosevka")
     (src "url('fonts/iosevka-slab-regular.woff2') format('woff2')"))
    (":root"
     (--ink "#222")
     (--paper "#fdfcf8")
     (--accent "#a33")
     (--muted "#777")
     (--code-fg "#222")
     (--code-bg "#f2f0eb")
     (--code-dim "#888"))
    ("body"
     (color "var(--ink)")
     (background-color "var(--paper)")
     (text-align "justify")
     (text-rendering "optimizeLegibility")
     (line-height "1.6")
     (text-autospace "normal")
     (font-family "NewCM, NewCMMath, SHSerif, serif")
     (font-weight "400"))
    ("q"
     (quotes "'\\\"' '\\\"'"))
    ("h1, h2, h3, h4, h5, h6, a, b"
     (font-weight "700"))
    ("a"
     (color "inherit")
     (text-decoration "underline")
     (text-decoration-color "color-mix(in srgb, var(--accent) 40%, transparent)")
     (text-decoration-thickness "1px")
     (text-underline-offset "3px"))
    ("a:hover"
     (color "var(--accent)")
     (text-decoration-color "var(--accent)"))
    ("code"
     (font-family "Iosevka")
     (color "var(--code-fg)")
     (background-color "var(--code-bg)")
     (padding "0.1em 0.3em")
     (border-radius "3px")
     (font-variant-ligatures "none"))
    ("pre:has(> code)"
     (line-height "1.25")
     (overflow-x "auto")
     (padding "0.8em 1em")
     (border-left "3px solid var(--accent)")
     (background-color "var(--code-bg)"))
    ("pre > code"
     (padding "0")
     (border-radius "0")
     (background-color "transparent"))
    ("@media print"
     ("pre:has(> code)"
      (font-size "9pt")
      (overflow "visible")
      (white-space "pre-wrap")
      (overflow-wrap "anywhere")))
    ("em"
     (font-style "normal")
     (font-family "Segoe Script, KaiTi, cursive"))
    ("math"
     (font-family "NewCMMath, SHSerif")
     (font-variant-ligatures "none"))
    ("h1 math, h2 math, h3 math, h4 math, h5 math, h6 math, a math, b math"
     (font-weight "700"))
    ("mtext"
     (font-weight "400"))
    ("ms"
     (font-family "Iosevka")
     (color "var(--code-fg)")
     (background-color "var(--code-bg)"))
    (".qed"
     (text-align "right"))
    ("cite"
     (font-style "normal"))
    (".slide"
     (break-inside "avoid")
     (border "2px solid black")
     (width "400px")
     (height "225px"))
    (".label"
     (break-inside "avoid"))
    (".dialogue"
     (width "100%")
     (border-top "1.5px solid black")
     (break-inside "avoid"))
    (".law"
     (width "100%")
     (border-top "1.5px solid black")
     (break-inside "avoid"))
    ("div.frame"
     (width "60%")
     (margin "auto")
     (padding "10px")
     (border "5px double black")
     (break-inside "avoid"))
    (".leftd"
     (width "48%"))
    (".middled"
     (width "15px"))
    (".dialogue td"
     (padding "5px")
     (text-align "left")
     (vertical-align "top"))
    (".dashed"
     (border "2.5px dashed var(--muted)"))
    (".small-caps"
     (font-variant "small-caps"))
    (".emm"
     (font-family "Segoe Script, KaiTi"))
    ("mtable.admissible > mtr:first-child > mtd"
     (border-bottom "1px dotted black")
     (padding-bottom "2px"))
    ))