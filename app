# Jalankan sekali: install.packages(c("shiny", "bslib", "quantmod"))
library(shiny); library(bslib); library(quantmod)

# Fundamental 2024, sumber: Bursa Efek (diambil 22 Juni 2025)
fund <- data.frame(
  Kode = c("BBCA","BBNI","BBRI","BBTN","BDMN","BMRI","BNGA","BNLI","BRIS","PNBN"),
  ROE  = c(22.78,12.79,19.34,9.10,6.12,22.14,12.56,8.15,15.30,5.23),
  PBV  = c(4.35,0.91,1.92,0.46,0.48,1.81,0.76,2.08,2.44,0.52),
  BOPO = c(39.99,51.69,58.31,39.45,70.17,42.85,36.11,35.89,55.02,36.99))
fund$Skor <- as.numeric(0.5*scale(fund$ROE) + 0.3*scale(fund$PBV) + 0.2*scale(-fund$BOPO))
fund <- fund[order(-fund$Skor), ]
CAP <- c(BMRI = 460133, BRIS = 114401, BNGA = 42113)  # Rp miliar, Juni 2025
WARNA <- c("#0f766e","#f59e0b","#2563eb","#dc2626","#7c3aed","#0891b2","#65a30d","#db2777","#78716c","#111827")

rupiah <- function(x) paste0("Rp", format(round(x), big.mark=".", decimal.mark=",", scientific=FALSE, trim=TRUE))
persen <- function(x) paste0(formatC(100*x, format="f", digits=2, decimal.mark=","), "%")

# Bobot tanpa nilai negatif dan berjumlah 100%
optimal <- function(f, nama) {
  o <- optim(rep(0, length(nama)), function(x) { w <- exp(x - max(x)); f(w/sum(w)) },
             method = "BFGS", control = list(maxit = 2000, reltol = 1e-12))
  w <- exp(o$par - max(o$par)); setNames(w/sum(w), nama)
}

analisis <- function(dari, sampai, k, rf) {
  kode <- c(paste0(fund$Kode, ".JK"), "^JKSE")
  harga <- do.call(merge, lapply(kode, function(s) Ad(suppressWarnings(
    getSymbols(s, src="yahoo", from=dari, to=sampai+1, auto.assign=FALSE)))))
  colnames(harga) <- c(fund$Kode, "IHSG")
  harga <- na.omit(harga)
  validate(need(nrow(harga) > 60, "Data terlalu pendek, perpanjang rentang tanggal."))
  ret <- as.matrix(diff(log(harga))[-1, ])
  
  calon <- head(fund$Kode, 5)  # tahap 1: 5 skor tertinggi
  kor <- cor(ret[, fund$Kode])
  komb <- combn(calon, k)
  sel <- komb[, which.min(apply(komb, 2, function(s) mean(kor[s, s][lower.tri(diag(k))])))]
  
  M <- ret[, "IHSG"]; R <- ret[, sel]; S <- cov(R); m <- colMeans(R); rfd <- rf/252
  beta <- apply(ret[, fund$Kode], 2, function(x) cov(x, M)/var(M))
  b <- beta[sel]; vr <- function(w) sum(w * (S %*% w))
  sharpe <- function(mu) function(w) -(sum(w*mu) - rfd)/sqrt(vr(w))
  
  bobot <- list(MVEP = optimal(function(w) 1e4*vr(w), sel))
  res <- sapply(sel, function(s) var(R[, s] - b[s]*M))
  erb <- (m - rfd)/b; o <- order(erb, decreasing=TRUE)
  Ci <- var(M)*cumsum(((m-rfd)*b/res)[o]) / (1 + var(M)*cumsum((b^2/res)[o]))
  ok <- which(erb[o] > Ci & erb[o] > 0)
  if (length(ok)) { z <- pmax(b/res*(erb - Ci[max(ok)]), 0); bobot$SIM <- setNames(z/sum(z), sel) }
  bobot$CAPM <- optimal(sharpe(rfd + b*(mean(M) - rfd)), sel)
  
  cap <- if (all(sel %in% names(CAP))) CAP[sel] else rep(1, k)
  prior <- 2.5 * S %*% (cap/sum(cap))
  P <- matrix(0, 1, k); P[which.max(m)] <- 1; P[which.min(m)] <- -1
  io <- solve(0.05 * P %*% S %*% t(P)); it <- solve(0.05 * S)
  mu <- as.numeric(solve(it + t(P) %*% io %*% P, it %*% prior + t(P) %*% io * (max(m) - min(m))))
  bobot$`Black-Litterman` <- optimal(function(w) 1e4*(vr(w) - sum(w*mu)), sel)
  
  nilai <- do.call(rbind, lapply(names(bobot), function(n) {
    rp <- as.numeric(R %*% bobot[[n]])
    q <- sort(rp)[ceiling(0.05*length(rp))]
    data.frame(Model=n, Return=mean(rp)*252, Risiko=sd(rp)*sqrt(252),
               Sharpe=(mean(rp)*252 - rf)/(sd(rp)*sqrt(252)), VaR1=max(0, -q),
               p=suppressWarnings(ks.test(rp, "pnorm", mean(rp), sd(rp))$p.value))
  }))
  list(harga=harga, ret=ret, sel=sel, kor=kor, beta=beta, bobot=bobot, nilai=nilai,
       rf=rf, rm=mean(M)*252, sampai=sampai, cap_ok=all(sel %in% names(CAP)))
}

vibes <- function(...) div(class="alert alert-success", strong("Artinya: "), paste0(...))
baca <- function(...) div(class="alert alert-info py-2", strong("Cara baca: "), ...)
kartu <- function(judul, ...) card(card_header(judul), ...)
huruf <- font_collection("Times New Roman","Times","serif")

ui <- page_sidebar(
  title = "Optimisasi Portofolio Saham PRIMBANK10",
  theme = bs_theme(version=5, primary="#0f766e", base_font=huruf, heading_font=huruf),
  fillable = FALSE,
  sidebar = sidebar(width=280,
                    dateInput("dari", "Data dari", "2022-01-01"),
                    dateInput("sampai", "Data sampai", "2025-06-22", max=Sys.Date()),
                    helpText("Default sekitar 3,5 tahun. Data panjang lebih stabil tapi membawa kondisi lama; data pendek lebih menggambarkan kondisi terbaru tapi gampang terpengaruh kejadian sesaat."),
                    sliderInput("k", "Jumlah saham dalam portofolio", 2, 5, 3, step=1),
                    numericInput("rf", "Risk-free rate (% per tahun)", 5.5, step=0.25),
                    helpText("Return pembanding yang minim risiko. Default BI-Rate Juni 2025."),
                    numericInput("modal", "Modal (Rp)", 100000000, min=1),
                    numericInput("hari", "Risiko untuk berapa hari bursa ke depan?", 1, min=1),
                    helpText("1 = satu hari bursa ke depan. Satu bulan sekitar 21."),
                    actionButton("jalan", "Analisis sekarang", class="btn-primary btn-lg"),
                    helpText("Harga yang dipakai: Adjusted Close, yaitu harga penutupan yang sudah memperhitungkan dividen (pembagian laba) dan stock split (pemecahan saham). Jadi keuntungan dari dividen ikut dihitung."),
                    helpText("Data fundamental: tahun 2024.")),
  uiOutput("awal"),
  navset_card_pill(
    nav_panel("1. Analisis data",
              baca("Semua harga disamakan mulai dari 100. Garis di 120 berarti sudah naik 20%, di 80 berarti turun 20%."),
              selectizeInput("lihat", "Saham di grafik", c(fund$Kode, "IHSG"), c(fund$Kode, "IHSG"), multiple=TRUE),
              kartu("Pergerakan harga", plotOutput("harga", height=380)),
              uiOutput("i1"),
              kartu("Analisis deskriptif return harian",
                    baca("Rata-rata adalah return harian. Standar deviasi dan variansi menunjukkan besarnya naik-turun (risiko). Min dan maks adalah return harian terendah dan tertinggi."),
                    tableOutput("statistik"))),
    nav_panel("2. Seleksi saham",
              baca("Seleksi dua tahap. Pertama, kesehatan bank dinilai dari fundamental. Kedua, dari yang skornya tinggi dipilih yang korelasinya rendah supaya risikonya tersebar."),
              uiOutput("i2"),
              kartu("Tahap 1: analisis fundamental",
                    p("ROE: kemampuan menghasilkan laba (makin besar makin baik). BOPO: efisiensi operasional (makin kecil makin baik). PBV: harga dibanding nilai buku; di sini PBV tinggi dinilai dipercaya pasar, tapi artinya juga lebih mahal. Skor = 50% ROE + 30% PBV + 20% BOPO."),
                    tableOutput("fund")),
              kartu("Tahap 2: korelasi 5 saham yang lolos tahap 1",
                    baca("Makin gelap dan mendekati 1, makin searah geraknya. Yang dicari angka kecil."),
                    plotOutput("kor", height=320), strong("Rata-rata korelasi tiap kombinasi (terkecil di atas)"), tableOutput("kombinasi"))),
    nav_panel("3. Optimisasi portofolio",
              uiOutput("i3"),
              kartu("Empat metode yang dipakai", tags$ul(
                tags$li(strong("MVEP:"), " mencari bobot dengan risiko paling kecil."),
                tags$li(strong("SIM:"), " menilai saham dari hubungannya dengan return pasar (IHSG)."),
                tags$li(strong("CAPM:"), " menilai return wajar berdasarkan risiko pasar (beta)."),
                tags$li(strong("Black-Litterman:"), " menggabungkan kondisi pasar dengan pandangan bahwa saham terkuat mengungguli yang terlemah."))),
              kartu("Bobot dana tiap model", baca("Satu batang sama dengan 100% modal. Tiap warna adalah porsi satu saham."),
                    plotOutput("porsi", height=300), tableOutput("tporsi"), textOutput("catatan"))),
    nav_panel("4. Evaluasi kinerja",
              uiOutput("i4"),
              kartu("Peringkat model (Sharpe tertinggi paling atas)",
                    baca("Sharpe Ratio mengukur apakah return sepadan dengan risikonya; makin besar makin baik. VaR 95% adalah batas rugi yang biasanya hanya terlampaui sekitar 5 dari 100 kali."),
                    tableOutput("risiko")),
              kartu("Peta return dan risiko",
                    baca("Titik abu-abu = campuran porsi acak. Berlian warna = hasil tiap model. Makin ke kiri atas makin baik: return tinggi, risiko kecil."),
                    plotOutput("peta", height=380)),
              kartu("Uji normalitas return (Kolmogorov-Smirnov)",
                    baca("p-value di bawah 0,05 = return tidak berdistribusi normal, sering ada lonjakan. Karena itu VaR dihitung langsung dari data asli (historical simulation)."),
                    tableOutput("normal"))),
    nav_panel("5. Keputusan", uiOutput("putus"), kartu("Alokasi modal", tableOutput("alokasi")),
              kartu("Simulasi: jika modal ditanam di awal periode",
                    baca("Garis hijau = portofolio pilihan, oranye = jika mengikuti IHSG, putus-putus = modal awal. Portofolio dianggap menginvestasikan kembali dividennya, sedangkan IHSG tidak menghitung dividen, jadi portofolio sedikit diuntungkan."),
                    plotOutput("simulasi", height=320), uiOutput("i5")))
  )
)

server <- function(input, output) {
  h <- eventReactive(input$jalan, {
    validate(need(isTRUE(input$dari < input$sampai), "Tanggal awal harus sebelum tanggal akhir."),
             need(isTRUE(input$sampai <= Sys.Date()), "Tanggal akhir tidak boleh melewati hari ini."),
             need(is.finite(input$rf), "Isi risk-free rate."),
             need(isTRUE(input$modal > 0 && input$hari >= 1), "Isi modal dan jumlah hari."))
    withProgress(message="Mengambil data dan menghitung...", {
      x <- tryCatch(analisis(input$dari, input$sampai, input$k, input$rf/100),
                    shiny.silent.error=function(e) stop(e), error=function(e) e)
      validate(need(!inherits(x, "error"), "Analisis gagal. Cek internet atau ganti tanggal."))
      x
    })
  })
  urut <- reactive({ v <- h()$nilai; v[order(-v$Sharpe), ] })
  best <- reactive(urut()[1, ])
  matriks <- reactive(do.call(cbind, h()$bobot))
  output$awal <- renderUI(if (input$jalan == 0)
    div(class="alert alert-success", "Atur pilihan di samping, klik Analisis sekarang, lalu ikuti tab 1 sampai 5."))
  
  output$harga <- renderPlot({ par(family="serif"); req(input$lihat)
    x <- as.matrix(h()$harga[, input$lihat]); n <- sweep(x, 2, x[1, ], "/")*100
    matplot(index(h()$harga), n, type="l", lty=1, lwd=1.5, col=WARNA, xaxt="n", xlab="", ylab="Awal = 100", bty="l")
    axis.Date(1, x=index(h()$harga)); abline(h=100, lty=3)
    legend("topleft", input$lihat, col=WARNA, lwd=3, bty="n", ncol=4)
  })
  output$i1 <- renderUI({
    r <- h()$ret[, fund$Kode]; m <- colMeans(r); s <- apply(r, 2, sd)
    vibes("Rata-rata return tertinggi: ", names(which.max(m)), ". Paling stabil: ", names(which.min(s)),
          ". Paling berfluktuasi: ", names(which.max(s)), ".")
  })
  output$statistik <- renderTable({
    r <- h()$ret
    data.frame(Saham=colnames(r), `Rata-rata`=colMeans(r), `Standar deviasi`=apply(r, 2, sd),
               Variansi=apply(r, 2, var), Min=apply(r, 2, min), Maks=apply(r, 2, max), check.names=FALSE)
  }, digits=5, striped=TRUE, width="100%")
  
  output$i2 <- renderUI({
    s <- h()$sel; z <- h()$kor[s, s]; r <- mean(z[lower.tri(z)])
    vibes("Tahap 1 meloloskan ", paste(head(fund$Kode, 5), collapse=", "), ". Tahap 2 memilih ", paste(s, collapse=", "), " dengan rata-rata korelasi ", sprintf("%.2f", r),
          if (r < 0.5) ", tergolong rendah. Saat satu turun, yang lain belum tentu ikut turun."
          else ", tergolong cukup searah. Saat satu turun, yang lain cenderung ikut.")
  })
  output$fund <- renderTable({
    f <- fund; f$`Tahap 1` <- ifelse(f$Kode %in% head(fund$Kode, 5), "Lolos", "-")
    f$`Tahap 2` <- ifelse(f$Kode %in% h()$sel, "Terpilih", "-"); f
  }, striped=TRUE, width="100%")
  output$kor <- renderPlot({ par(family="serif")
    s <- head(fund$Kode, 5); z <- h()$kor[s, s]; k <- length(s)
    image(1:k, 1:k, z, col=hcl.colors(20, "Teal", rev=TRUE), zlim=c(0,1), axes=FALSE, xlab="", ylab="")
    axis(1, 1:k, s); axis(2, 1:k, s, las=1)
    text(row(z), col(z), sprintf("%.2f", z), col=ifelse(z > 0.6, "white", "black"))
  })
  
  output$kombinasi <- renderTable({
    z <- h()$kor; komb <- combn(head(fund$Kode, 5), length(h()$sel))
    r <- apply(komb, 2, function(s) mean(z[s, s][lower.tri(z[s, s])]))
    data.frame(Kombinasi=apply(komb, 2, paste, collapse=", "), `Rata-rata korelasi`=r, check.names=FALSE)[order(r), ]
  }, digits=3, striped=TRUE, width="100%")
  
  output$i3 <- renderUI({
    v <- best(); w <- h()$bobot[[v$Model]]
    vibes("Menurut model terbaik (", v$Model, "), dari tiap Rp100.000, sekitar ", rupiah(100000*max(w)),
          " masuk ke ", names(which.max(w)), ".")
  })
  output$porsi <- renderPlot({ par(family="serif")
    b <- 100*matriks()
    barplot(b, col=WARNA[seq_len(nrow(b))], border="white", ylab="%", xlim=c(0, ncol(b)*1.5),
            legend.text=rownames(b), args.legend=list(x="right", bty="n"))
  })
  output$tporsi <- renderTable({
    b <- matriks(); data.frame(Saham=rownames(b), apply(b, 2, persen), check.names=FALSE)
  }, striped=TRUE, width="100%")
  output$catatan <- renderText(paste0(
    if (is.null(h()$bobot$SIM)) "SIM tidak menghasilkan portofolio karena tidak ada saham dengan return yang cukup di atas risk-free. ",
    if (h()$rm < h()$rf) "IHSG periode ini kalah dari risk-free, jadi hasil CAPM perlu dibaca hati-hati. ",
    if (!h()$cap_ok) "Black-Litterman: ukuran bank tidak lengkap, jadi dianggap sama besar."))
  output$i4 <- renderUI({
    v <- best()
    vibes("Model terbaik adalah ", v$Model, " dengan Sharpe ", sprintf("%.2f", v$Sharpe),
          if (v$Sharpe > 0) ". Return-nya di atas risk-free." else ". Namun return-nya masih di bawah risk-free.")
  })
  output$risiko <- renderTable({
    v <- urut(); rugi <- v$VaR1*sqrt(input$hari)
    data.frame(Peringkat=seq_len(nrow(v)), Model=v$Model, `Return per tahun`=persen(v$Return),
               `Risiko per tahun`=persen(v$Risiko), `VaR 95%`=persen(rugi), `Batas rugi`=rupiah(rugi*input$modal),
               Sharpe=sprintf("%.3f", v$Sharpe), check.names=FALSE)
  }, striped=TRUE, hover=TRUE, width="100%")
  output$peta <- renderPlot({ par(family="serif")
    x <- h(); R <- x$ret[, x$sel]; v <- urut()
    set.seed(1); W <- matrix(rexp(3000*ncol(R)), ncol=ncol(R)); W <- W/rowSums(W)
    sd_ <- 100*sqrt(rowSums((W %*% cov(R))*W)*252); mu <- 100*as.numeric(W %*% colMeans(R))*252
    plot(sd_, mu, pch=16, col="#d1d5db", bty="l", xlab="Risiko per tahun (%)", ylab="Return per tahun (%)",
         xlim=range(sd_, 100*v$Risiko), ylim=range(mu, 100*v$Return))
    cl <- WARNA[seq_len(nrow(v))]
    points(100*v$Risiko, 100*v$Return, pch=18, cex=2.8, col=cl)
    legend("topleft", v$Model, col=cl, pch=18, pt.cex=1.6, bty="n")
  })
  output$normal <- renderTable({
    v <- urut()
    data.frame(Model=v$Model, `p-value`=format.pval(v$p, digits=3),
               Kesimpulan=ifelse(v$p < 0.05, "Tidak normal", "Tidak ada bukti menyimpang dari normal"), check.names=FALSE)
  }, striped=TRUE, width="100%")
  
  output$putus <- renderUI({
    v <- best(); layak <- v$Sharpe > 0
    tagList(
      div(class=paste("alert", if (layak) "alert-success" else "alert-danger"),
          h3(if (layak) paste("Rekomendasi: portofolio", v$Model) else "Belum layak diinvestasikan"),
          if (layak) "Return dan risikonya paling seimbang dibanding model lain."
          else "Tidak ada model dengan return di atas risk-free."),
      if (layak) layout_columns(
        value_box("Return historis per tahun", persen(v$Return), theme="primary"),
        value_box(paste("Batas rugi", input$hari, "hari bursa"), rupiah(v$VaR1*sqrt(input$hari)*input$modal), theme="warning")),
      helpText("Dihitung dari data masa lalu, bukan jaminan."))
  })
  output$alokasi <- renderTable({
    x <- h(); v <- best(); validate(need(v$Sharpe > 0, "Belum ada alokasi yang disarankan."))
    w <- x$bobot[[v$Model]]
    data.frame(Saham=x$sel, Porsi=persen(w), Dana=rupiah(w*input$modal))
  }, striped=TRUE, width="100%")
  nilai_modal <- reactive({
    x <- h(); p <- as.matrix(x$harga); n <- sweep(p, 2, p[1, ], "/")
    list(tgl=index(x$harga), porto=input$modal*as.numeric(n[, x$sel] %*% x$bobot[[best()$Model]]),
         ihsg=input$modal*n[, "IHSG"])
  })
  output$simulasi <- renderPlot({ par(family="serif")
    z <- nilai_modal()
    plot(z$tgl, z$porto/1e6, type="l", lwd=3, col=WARNA[1], bty="l", xlab="", ylab="Nilai (juta Rp)",
         ylim=range(z$porto, z$ihsg)/1e6)
    lines(z$tgl, z$ihsg/1e6, lwd=2, col=WARNA[2]); abline(h=input$modal/1e6, lty=3)
  })
  output$i5 <- renderUI({
    z <- nilai_modal()
    vibes("Modal ", rupiah(input$modal), " menjadi ", rupiah(tail(z$porto, 1)), ". Jika mengikuti IHSG menjadi ",
          rupiah(tail(z$ihsg, 1)), ". Nilai terendah selama periode ", rupiah(min(z$porto)),
          ". Ini simulasi ke belakang, jadi biasanya kelihatan lebih bagus dari kenyataan.")
  })
}

shinyApp(ui, server)
