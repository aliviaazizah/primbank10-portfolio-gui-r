# Alokasi Investasi Saham Bank (PRIMBANK10)

Aplikasi R Shiny yang membantu investor memutuskan saham bank mana yang dibeli dan berapa porsi dananya, dengan risiko yang ditampilkan dalam rupiah.

**Laporan lengkap:** https://aliviaazizah.github.io/primbank10-portfolio-gui-r/

**Demo video:** https://drive.google.com/file/d/1Q8c2OKM-L9wEsW5B_xS09zfgBDmm9wIY/view?usp=sharing

![Demo aplikasi](images/demo.gif)

## Business understanding

**Masalah.** Investor ritel dan analis sering memilih saham dari return masa lalu saja. Cara ini mengabaikan dua hal: kesehatan bank penerbitnya, dan saham yang bergerak searah sehingga risikonya menumpuk.

**Pengguna dan keputusan.** Investor atau analis portofolio yang harus memutuskan (1) saham bank apa yang dibeli, (2) berapa porsi tiap saham, dan (3) berapa kerugian harian yang masih wajar ditanggung.

**Pendekatan.**
1. Seleksi fundamental (data diambil dari bursa efek laporan keuangan tahun 2024): skor ROE 50%, PBV 30%, BOPO 20% dari 10 saham PRIMBANK10, ambil 5 teratas.
2. Seleksi korelasi: pilih kombinasi saham dengan rata-rata korelasi terendah agar risiko tersebar.
3. Alokasi dengan 4 metode: MVEP, Single Index Model, CAPM, Black-Litterman.
4. Evaluasi: Sharpe Ratio dan VaR 95% (historical simulation) dalam persen dan rupiah.
5. Simulasi nilai modal dibanding IHSG.

## Hasil (data 2022-01-01 sampai 2025-06-22)
Saham terpilih: BBCA, BRIS, BNGA.

| Model | Return/tahun | Risiko/tahun | Sharpe | VaR 95% harian |
|---|---|---|---|---|
| Single Index | 26,32% | 21,47% | 0,970 | 1,84% |
| Black-Litterman | 21,71% | 22,13% | 0,732 | 1,89% |
| MVEP | 17,93% | 17,94% | 0,693 | 1,65% |
| CAPM | 11,94% | 41,50% | 0,155 | 3,77% |

![Bobot dana tiap model](images/bobot.png)
![Peringkat model](images/evaluasi.png)
![Rekomendasi dan alokasi](images/keputusan.png)

## Rekomendasi
Portofolio **Single Index Model** dipilih karena Sharpe Ratio tertinggi (0,970), artinya return paling sepadan dengan risikonya. Untuk Rp 100 juta, kerugian harian di atas Rp 1,84 juta hanya terjadi sekitar 5% hari. Alokasinya 100% di BNGA. Jika investor menginginkan dana tersebar, MVEP (BBCA 43%, BRIS 5%, BNGA 52%) memiliki risiko terendah.

## Keterbatasan
- Single Index menaruh seluruh dana di satu saham, sehingga tidak terdiversifikasi.
- Bobot dan evaluasi memakai data yang sama (in-sample), jadi hasilnya cenderung terlihat lebih baik dari kenyataan.
- CAPM tidak wajar pada periode ini karena IHSG kalah dari risk-free rate.
- Data fundamental hanya tahun 2024 (Stockbit, diambil 22 Juni 2025).
- Hasil dihitung dari data masa lalu, bukan jaminan atau saran investasi.

## Menjalankan
```r
install.packages(c("shiny", "bslib", "quantmod"))
shiny::runApp()
```
Harga saham diambil langsung dari Yahoo Finance, jadi perlu internet.

## Teknologi
R, Shiny, bslib, quantmod, Quarto.
