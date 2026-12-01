install.packages("qrcode")

library(qrcode)

code <- qr_code("https://xmrvw.github.io/repositorio_tcc/")

plot(code)

generate_svg(code, filename = "qr_tcc.svg")