import pypdfium2 as pdfium

source = r"C:\anvorguesa\BSXXII\reports\qa\Informe_proyecto_BSXXII.pdf"
output = r"C:\anvorguesa\BSXXII\reports\qa"
pdf = pdfium.PdfDocument(source)
for index in range(len(pdf)):
    page = pdf[index]
    image = page.render(scale=1.35).to_pil()
    image.save(f"{output}\\page-{index + 1:02}.png")
print(f"{len(pdf)} pages rendered")
