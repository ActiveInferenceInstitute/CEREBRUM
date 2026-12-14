-- Pandoc's MathML writer cannot parse the legacy TeX font switch in
-- subscripts such as D_{\rm KL}. Normalize that typography only for HTML.
function Math(formula)
  formula.text = formula.text:gsub("{\\rm%s+([A-Za-z]+)}", "{\\mathrm{%1}}")
  return formula
end
