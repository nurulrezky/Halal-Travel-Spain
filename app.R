# =====================================================================
# Dashboard: Sulitnya Wisatawan Muslim Menemukan Makanan Halal
#            di Destinasi Wisata Minoritas Muslim (studi kasus Spanyol, 2016-2025)
#
# VERSI BARU:
#  - Palet warna: Veranda Blue, Sky Cloud, Lychee, Melon, Cupid Pink
#  - Slider / filter interaktif di menu "Deskriptif dan plot" dan "Regresi"
#  - 3 bahasa (Indonesia, English, Espanol), pilihan di kanan atas header
#  - Menu "Landasan literatur" dari berkas jurnal_wisata_halal.csv
#  - Menu BARU "Peluang bisnis" dari peluang_bisnis_wisata_halal_spanyol.csv
#  - TAMPILAN BARU: header dengan mode terang/gelap, pilihan banyak bahasa,
#    aksesibilitas layar (A-/A/A+, kontras tinggi, ramah buta warna),
#    kartu KPI berwarna, dan menu Peluang bisnis berbentuk kartu
#
# Kerangka tetap: library -> ui <- dashboardPage(header, sidebar, body)
#                 -> server -> shinyApp
#
# File yang harus satu folder dengan app.R:
#   data_turis_spanyol_2016-2025_rapi.csv
#   tren_restoran_halal_2016-2025.csv
#   direktori_halal_spanyol.csv
#   jurnal_wisata_halal.csv
#   peluang_bisnis_wisata_halal_spanyol.csv (BARU)
#   restoran_halal_osm.csv, ringkasan_osm_kota.csv   (opsional)
# Paket (pasang sekali): shiny, shinydashboard, DT, ggplot2, leaflet
#
# Simpan / buka file ini dengan encoding UTF-8 (File > Reopen with Encoding).
# =====================================================================

library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(leaflet)

# ---------------------------------------------------------------- Warna ----
# Palet dari gambar: Veranda Blue, Sky Cloud, Lychee, Melon, Cupid Pink.
# DEEP dan MID adalah turunan lebih gelap dari Veranda Blue, dipakai untuk
# teks dan garis supaya tetap terbaca di atas latar terang.
VERANDA <- "#6BB1AD"   # Veranda Blue
SKY     <- "#A7BCBD"   # Sky Cloud
LYCHEE  <- "#EDECDB"   # Lychee
MELON   <- "#E5A9A9"   # Melon
CUPID   <- "#E6748E"   # Cupid Pink
DEEP    <- "#2A5654"   # turunan gelap (judul, teks)
MID     <- "#3E7E7A"   # turunan sedang (garis, batang)
INK     <- "#2B4B4A"   # teks sumbu

WARNA_WILAYAH <- c("Comunidad de Madrid" = CUPID, "Cataluna" = DEEP, "Andalucia" = VERANDA,
                   "Comunidad Valenciana" = "#C9A66B", "Region de Murcia" = "#9B7FB5",
                   "Illes Balears" = "#5E8FC7", "Aragon" = MELON,
                   "Pais Vasco" = "#B85C7A", "Canarias" = SKY)

# ----------------------------------------------------------- Terjemahan ----
# T3(indonesia, english, espanol). Kunci dipakai lewat tx("kunci") di server.
# Template yang berisi %s diisi lewat tf("kunci", ...). Tanda persen ditulis %%.
T3 <- function(id, en, es) c(id = id, en = en, es = es)

TR <- list(
  # ---- umum
  all        = T3("Semua", "All", "Todos"),
  flt        = T3("Filter", "Filters", "Filtros"),
  plot       = T3("Plot", "Plot", "Gráfico"),
  no_match   = T3("Tidak ada data yang cocok dengan filter.", "No data matches the filters.", "Ningún dato coincide con los filtros."),
  no_num     = T3("Tidak ada angka untuk pilihan ini (sudah masuk agregat lain).",
                  "No figures for this selection (already included in another aggregate).",
                  "No hay cifras para esta selección (ya incluida en otro agregado)."),
  no_biz     = T3("Tidak ada usaha yang cocok dengan filter.", "No business matches the filters.", "Ningún negocio coincide con los filtros."),
  no_cuisine = T3("Tidak ada data masakan.", "No cuisine data.", "No hay datos de cocina."),
  no_osm     = T3("Tidak ada restoran halal tercatat untuk filter ini.", "No halal restaurants recorded for this filter.", "No hay restaurantes halal registrados para este filtro."),
  no_osm_file = T3("Data OpenStreetMap belum ada. Jalankan ambil_data_osm.R dulu, lalu letakkan dua file CSV hasilnya di folder yang sama dengan app.R.",
                   "OpenStreetMap data not found. Run ambil_data_osm.R first, then place the two resulting CSV files in the same folder as app.R.",
                   "Aún no hay datos de OpenStreetMap. Ejecuta primero ambil_data_osm.R y coloca los dos CSV resultantes en la misma carpeta que app.R."),
  no_osm_sum = T3("Belum ada ringkasan per kota.", "No city summary yet.", "Aún no hay resumen por ciudad."),
  y_share    = T3("Porsi dari total turis (%)", "Share of total tourists (%)", "Proporción del total de turistas (%)"),
  y_mil      = T3("Juta turis", "Million tourists", "Millones de turistas"),
  y_ribu     = T3("Ribu turis", "Thousand tourists", "Miles de turistas"),
  u_short    = T3("jt", "M", "M"),
  u_juta     = T3("juta", "million", "millones"),
  year       = T3("Tahun", "Year", "Año"),
  
  # ---- menu
  m_home   = T3("Beranda", "Home", "Inicio"),
  m_lit    = T3("Landasan literatur", "Literature basis", "Base bibliográfica"),
  m_data   = T3("Lihat data", "View data", "Ver datos"),
  m_desk   = T3("Deskriptif dan plot", "Descriptives and plots", "Descriptivos y gráficos"),
  m_muslim = T3("Wisatawan Muslim", "Muslim travellers", "Turistas musulmanes"),
  m_resto  = T3("Restoran halal", "Halal restaurants", "Restaurantes halal"),
  m_reg    = T3("Regresi", "Regression", "Regresión"),
  m_cat    = T3("Catatan data", "Data notes", "Notas de datos"),
  side_note = T3("Sumber data: INE Frontur 2016-2025, Mastercard-CrescentRating GMTI 2026, CEU CEFAS, jurnal dan artikel literatur, serta data gerai dan direktori usaha halal yang dikumpulkan kelompok.",
                 "Data sources: INE Frontur 2016-2025, Mastercard-CrescentRating GMTI 2026, CEU CEFAS, journal and literature sources, plus halal outlet and business directory data collected by the group.",
                 "Fuentes: INE Frontur 2016-2025, Mastercard-CrescentRating GMTI 2026, CEU CEFAS, literatura académica y datos de locales y directorio de negocios halal recopilados por el grupo."),
  
  # ---- beranda
  hero_tag   = T3("Studi kasus: Spanyol, 2016-2025", "Case study: Spain, 2016-2025", "Estudio de caso: España, 2016-2025"),
  hero_title = T3("Sulitnya Wisatawan Muslim Menemukan Makanan Halal di Destinasi Wisata Minoritas Muslim",
                  "Why Muslim Travellers Struggle to Find Halal Food in Muslim-Minority Destinations",
                  "La dificultad de los turistas musulmanes para encontrar comida halal en destinos de minoría musulmana"),
  hero_desc  = T3("Dashboard ini menggabungkan data kunjungan wisatawan asing (INE Spanyol), posisi Spanyol di indeks wisata Muslim dunia, estimasi jumlah gerai halal, direktori usaha halal di 15 kota, dan landasan dari literatur ilmiah.",
                  "This dashboard combines foreign visitor data (INE Spain), Spain's position in the global Muslim travel index, estimated halal outlet counts, a halal business directory for 15 cities, and evidence from the academic literature.",
                  "Este panel combina datos de visitantes extranjeros (INE España), la posición de España en el índice mundial de turismo musulmán, estimaciones de locales halal, un directorio de negocios halal de 15 ciudades y evidencia de la literatura académica."),
  ttl_insight     = T3("Temuan utama", "Key findings", "Hallazgos principales"),
  ttl_home_region = T3("Dari kawasan mana turis datang?", "Which regions do tourists come from?", "¿De qué regiones llegan los turistas?"),
  ttl_lit_home    = T3("Mengapa isu ini penting? Landasan dari literatur", "Why this issue matters: evidence from the literature", "¿Por qué importa este tema? Evidencia de la literatura"),
  lit_home_hint   = T3("Buka menu 'Landasan literatur' untuk daftar lengkap sumber, filter, dan grafik topik.",
                       "Open the 'Literature basis' menu for the full list of sources, filters and topic charts.",
                       "Abre el menú 'Base bibliográfica' para ver la lista completa de fuentes, filtros y gráficos de temas."),
  k_tur   = T3("Turis asing di Spanyol, %s", "Foreign tourists in Spain, %s", "Turistas extranjeros en España, %s"),
  k_tur_n = T3("Naik %s%% dari %s", "Up %s%% from %s", "Un %s%% más que en %s"),
  k_mus   = T3("Turis dari Turki, Arab Saudi, dan UEA", "Tourists from Turkey, Saudi Arabia and the UAE", "Turistas de Turquía, Arabia Saudí y EAU"),
  k_mus_n = T3("%s juta orang, %s kali lipat dari %s", "%s million people, %s times the %s level", "%s millones de personas, %s veces el nivel de %s"),
  k_ger   = T3("Estimasi gerai halal di Spanyol, %s", "Estimated halal outlets in Spain, %s", "Locales halal estimados en España, %s"),
  k_ger_n = T3("Sekitar %s kali lipat dari %s", "About %s times the %s level", "Unas %s veces el nivel de %s"),
  k_dir   = T3("Usaha halal dalam direktori", "Halal businesses in the directory", "Negocios halal en el directorio"),
  k_dir_n = T3("%s kota, %s%% tersertifikasi resmi", "%s cities, %s%% officially certified", "%s ciudades, %s%% con certificación oficial"),
  
  ins1 = T3("Tiga negara teratas (%s) menyumbang %s%% dari %s juta turis asing pada %s.",
            "The top three countries (%s) account for %s%% of the %s million foreign tourists in %s.",
            "Los tres países principales (%s) aportan el %s%% de los %s millones de turistas extranjeros en %s."),
  ins2 = T3("Turis dari tiga negara mayoritas Muslim yang dicatat tersendiri oleh INE (Turki, Arab Saudi, UEA) naik dari %s ribu (%s) menjadi %s ribu (%s), atau %s kali lipat (total turis: %s kali lipat). Porsinya baru sekitar %s%%. Indonesia, Malaysia, dan Maroko tidak dipisahkan INE, jadi angka ini hanya gambaran kasar.",
            "Tourists from the three Muslim-majority countries that INE reports separately (Turkey, Saudi Arabia, UAE) rose from %s thousand (%s) to %s thousand (%s), or %s times (total tourists: %s times). Their share is still only about %s%%. INE does not separate Indonesia, Malaysia or Morocco, so this is only a rough picture.",
            "Los turistas de los tres países de mayoría musulmana que el INE registra por separado (Turquía, Arabia Saudí, EAU) pasaron de %s mil (%s) a %s mil (%s), es decir %s veces (total de turistas: %s veces). Su peso sigue siendo de apenas el %s%%. El INE no separa Indonesia, Malasia ni Marruecos, así que es solo una imagen aproximada."),
  ins3 = T3("Estimasi gerai halal naik sekitar %s kali lipat (%s-%s), sedangkan jumlah turis naik %s%%. Pasokan bertambah, tetapi tetap terpusat di kota besar dan belum tentu mudah ditemukan wisatawan.",
            "Estimated halal outlets grew about %s times (%s-%s), while tourist numbers grew %s%%. Supply is increasing, but it stays concentrated in large cities and is not necessarily easy for visitors to find.",
            "Los locales halal estimados crecieron unas %s veces (%s-%s), mientras que los turistas aumentaron un %s%%. La oferta crece, pero sigue concentrada en grandes ciudades y no siempre es fácil de encontrar para el visitante."),
  ins4 = T3("Saat pandemi 2020, jumlah turis anjlok sekitar %s%% dari 2019, sedangkan estimasi gerai halal hanya turun sekitar %s%%.",
            "During the 2020 pandemic, tourist numbers fell about %s%% from 2019, while estimated halal outlets fell only about %s%%.",
            "Durante la pandemia de 2020, los turistas cayeron un %s%% respecto a 2019, mientras que los locales halal estimados bajaron solo un %s%%."),
  ins5 = T3("Dalam direktori, %s dari %s usaha tersertifikasi halal resmi dan bebas alkohol. Sisanya hanya ramah Muslim dan masih menyediakan alkohol, jadi wisatawan perlu memeriksa sendiri.",
            "In the directory, %s of %s businesses are officially halal-certified and alcohol-free. The rest are only Muslim-friendly and still serve alcohol, so travellers need to check for themselves.",
            "En el directorio, %s de %s negocios tienen certificación halal oficial y no sirven alcohol. El resto son solo aptos para musulmanes y aún sirven alcohol, por lo que el viajero debe comprobarlo."),
  ins6 = T3("Hanya %s dari %s usaha yang memasukkan unsur masakan Spanyol, Andalusia, paella, atau tapas. Sisanya masakan Timur Tengah, Afrika Utara, atau Asia Selatan, jadi pilihan halal lebih banyak berupa masakan asing daripada kuliner lokal. %s punya usaha terbanyak dalam daftar (%s), tetapi daftar ini belum mewakili seluruh usaha halal.",
            "Only %s of %s businesses include Spanish, Andalusian, paella or tapas elements. The rest serve Middle Eastern, North African or South Asian food, so halal options are mostly foreign cuisine rather than local dishes. %s has the most businesses in the list (%s), but the list does not represent all halal businesses.",
            "Solo %s de %s negocios incluyen cocina española, andaluza, paella o tapas. El resto ofrece cocina de Oriente Medio, norte de África o sur de Asia, así que la oferta halal es sobre todo de cocina extranjera y no local. %s tiene más negocios en la lista (%s), pero la lista no representa a todos los negocios halal."),
  ins7 = T3("Di OpenStreetMap, hanya %s%% dari %s tempat makan di %s kota ditandai halal. Angka ini bergantung pada kelengkapan pengisian relawan.",
            "On OpenStreetMap, only %s%% of %s eateries in %s cities are tagged halal. This depends on how completely volunteers fill in the map.",
            "En OpenStreetMap, solo el %s%% de %s locales de comida en %s ciudades está etiquetado como halal. Depende de lo completo que sea el trabajo de los voluntarios."),
  
  # ---- landasan literatur
  lit_missing = T3("Berkas jurnal_wisata_halal.csv tidak ditemukan. Letakkan di folder yang sama dengan app.R.",
                   "jurnal_wisata_halal.csv was not found. Place it in the same folder as app.R.",
                   "No se encontró jurnal_wisata_halal.csv. Colócalo en la misma carpeta que app.R."),
  lit_banner  = T3("Bagian ini berisi bukti dari literatur yang mendasari pemilihan isu. Judul artikel ditampilkan dalam bahasa aslinya, sedangkan ringkasannya mengikuti bahasa yang dipilih.",
                   "This section holds the literature evidence behind the choice of this issue. Article titles are shown in their original language, while summaries follow the selected language.",
                   "Esta sección reúne la evidencia de la literatura que respalda la elección del tema. Los títulos de los artículos se muestran en su idioma original y los resúmenes siguen el idioma elegido."),
  lit_grp     = T3("Kumpulan sumber", "Source group", "Grupo de fuentes"),
  lit_min     = T3("Minimal muncul di (%) sumber", "Minimum appearing in (%) of sources", "Mínimo presente en (%) de las fuentes"),
  lit_k1_l    = T3("Sumber dalam filter", "Sources in filter", "Fuentes en el filtro"),
  lit_k1_n    = T3("Dari total %s sumber", "Out of %s sources in total", "De un total de %s fuentes"),
  lit_k2_l    = T3("Kumpulan sumber", "Source groups", "Grupos de fuentes"),
  lit_k2_n    = T3("Dikumpulkan empat kelompok", "Collected by four groups", "Reunidas por cuatro grupos"),
  lit_k3_l    = T3("Muslim Indonesia mengutamakan makanan halal saat liburan", "Indonesian Muslims prioritise halal food when on holiday", "Musulmanes indonesios priorizan la comida halal en vacaciones"),
  lit_k3_n    = T3("Survei Vero dan GMO-Z (sumber no. 20)", "Vero and GMO-Z survey (source no. 20)", "Encuesta de Vero y GMO-Z (fuente n.º 20)"),
  lit_k4_l    = T3("Sumber yang menyebut Spanyol atau Eropa", "Sources mentioning Spain or Europe", "Fuentes que mencionan España o Europa"),
  lit_k4_n    = T3("Dicek pada judul dan deskripsi", "Checked in titles and summaries", "Comprobado en títulos y resúmenes"),
  lit_t_topic = T3("Topik yang sering muncul di literatur", "Topics that appear often in the literature", "Temas frecuentes en la literatura"),
  lit_t_grp   = T3("Jumlah sumber per kumpulan", "Number of sources per group", "Número de fuentes por grupo"),
  lit_t_facts = T3("Fakta pendukung dari literatur", "Supporting facts from the literature", "Hechos de apoyo de la literatura"),
  lit_t_tbl   = T3("Daftar sumber literatur", "List of literature sources", "Lista de fuentes bibliográficas"),
  lit_topic_note = T3("Dihitung dengan pencocokan kata kunci pada judul dan deskripsi, bukan membaca teks lengkap. Satu sumber bisa masuk ke lebih dari satu topik.",
                      "Counted by keyword matching on titles and summaries, not by reading full texts. One source can fall under more than one topic.",
                      "Contado por coincidencia de palabras clave en títulos y resúmenes, no leyendo los textos completos. Una fuente puede pertenecer a varios temas."),
  lit_tbl_note = T3("Deskripsi bertanda 'diambil dari judul' berarti isi artikel belum dibaca langsung, jadi bukti dari sumber itu lebih lemah.",
                    "Descriptions marked 'taken from the title' mean the article body was not read directly, so evidence from those sources is weaker.",
                    "Las descripciones marcadas como 'tomadas del título' indican que no se leyó el cuerpo del artículo, por lo que su evidencia es más débil."),
  lit_c_no    = T3("No", "No", "N.º"),
  lit_c_grp   = T3("Kumpulan", "Group", "Grupo"),
  lit_c_title = T3("Judul artikel", "Article title", "Título del artículo"),
  lit_c_body  = T3("Isi / pembahasan", "Summary / discussion", "Resumen / discusión"),
  lit_c_link  = T3("Tautan", "Link", "Enlace"),
  lit_open    = T3("Buka", "Open", "Abrir"),
  top_makanan    = T3("Makanan halal / kuliner", "Halal food / culinary", "Comida halal / gastronomía"),
  top_ibadah     = T3("Fasilitas ibadah dan atribut syariah", "Prayer facilities and Shariah attributes", "Instalaciones de oración y atributos de la sharía"),
  top_sertifikasi = T3("Sertifikasi dan standar halal", "Halal certification and standards", "Certificación y normas halal"),
  top_niat       = T3("Niat berkunjung / kunjungan ulang", "Visit / revisit intention", "Intención de visita / revisita"),
  top_informasi  = T3("Informasi dan bahasa", "Information and language", "Información e idioma"),
  top_jepang_korea = T3("Studi di Jepang / Korea", "Studies on Japan / Korea", "Estudios sobre Japón / Corea"),
  top_bali       = T3("Studi di Bali", "Studies on Bali", "Estudios sobre Bali"),
  top_sentimen   = T3("Media sosial dan analisis sentimen", "Social media and sentiment analysis", "Redes sociales y análisis de sentimiento"),
  top_aplikasi   = T3("Aplikasi mobile", "Mobile apps", "Aplicaciones móviles"),
  f_89   = T3("Survei Vero dan GMO-Z: 89% Muslim Indonesia mengutamakan ketersediaan makanan halal saat liburan (sumber no. 20).",
              "Vero and GMO-Z survey: 89% of Indonesian Muslims put halal food availability first when on holiday (source no. 20).",
              "Encuesta de Vero y GMO-Z: el 89% de los musulmanes indonesios prioriza la disponibilidad de comida halal en vacaciones (fuente n.º 20)."),
  f_food = T3("Ketersediaan makanan halal disebut menentukan pilihan destinasi dan kepuasan wisatawan Muslim, termasuk ke negara non-Muslim (sumber no. 22, 27, 28, 29).",
              "Halal food availability is reported to shape destination choice and satisfaction of Muslim tourists, including in non-Muslim countries (sources no. 22, 27, 28, 29).",
              "La disponibilidad de comida halal influye en la elección de destino y en la satisfacción de los turistas musulmanes, también en países no musulmanes (fuentes n.º 22, 27, 28, 29)."),
  f_hard = T3("Di negara minoritas Muslim, mencari makanan halal sering sulit: Jepang (no. 12-15), Korea Selatan (no. 16), Muslim milenial Indonesia (no. 10), serta ulasan media populer (no. 18, 19).",
              "In Muslim-minority countries, finding halal food is often hard: Japan (no. 12-15), South Korea (no. 16), Indonesian millennial Muslims (no. 10), and popular media reviews (no. 18, 19).",
              "En países de minoría musulmana, encontrar comida halal suele ser difícil: Japón (n.º 12-15), Corea del Sur (n.º 16), musulmanes milenials indonesios (n.º 10) y reseñas de medios populares (n.º 18, 19)."),
  f_cert = T3("Sertifikasi halal belum terstandar dan tidak konsisten antar destinasi (sumber no. 24, 25, 30).",
              "Halal certification is not standardised and is inconsistent across destinations (sources no. 24, 25, 30).",
              "La certificación halal no está normalizada y es inconsistente entre destinos (fuentes n.º 24, 25, 30)."),
  f_info = T3("Informasi halal berbahasa Inggris masih minim, padahal informasi halal di area wisata dinilai atribut yang sangat penting (sumber no. 14, 22).",
              "English-language halal information is still scarce, even though halal information at tourist sites is rated a very important attribute (sources no. 14, 22).",
              "La información halal en inglés sigue siendo escasa, aunque la información halal en las zonas turísticas se considera un atributo muy importante (fuentes n.º 14, 22)."),
  f_gap0 = T3("Dari %s sumber, tidak ada yang menyebut Spanyol atau Eropa di judul maupun deskripsi (pengecekan kata kunci). Data Spanyol pada dashboard ini karena itu melengkapi literatur yang ada.",
              "Of %s sources, none mentions Spain or Europe in the title or summary (keyword check). The Spanish data in this dashboard therefore complements the existing literature.",
              "De %s fuentes, ninguna menciona España ni Europa en el título o resumen (comprobación por palabras clave). Por ello los datos de España de este panel complementan la literatura existente."),
  f_gap1 = T3("Dari %2$s sumber, %1$s menyebut Spanyol atau Eropa di judul atau deskripsi (pengecekan kata kunci).",
              "Of %2$s sources, %1$s mention Spain or Europe in the title or summary (keyword check).",
              "De %2$s fuentes, %1$s mencionan España o Europa en el título o resumen (comprobación por palabras clave)."),
  
  # ---- lihat data
  data_title = T3("Data yang dipakai dashboard", "Data used by the dashboard", "Datos que usa el panel"),
  dt_ine     = T3("Wisatawan (INE)", "Tourists (INE)", "Turistas (INE)"),
  dt_tren    = T3("Tren gerai halal", "Halal outlet trend", "Tendencia de locales halal"),
  dt_dir     = T3("Direktori usaha halal", "Halal business directory", "Directorio de negocios halal"),
  f_year_cb  = T3("Tahun", "Year", "Año"),
  f_cat1     = T3("Kategori", "Category", "Categoría"),
  dl         = T3("Unduh CSV", "Download CSV", "Descargar CSV"),
  c_es   = T3("Negara (Spanyol)", "Country (Spanish name)", "País (nombre en español)"),
  c_id   = T3("Negara (nama sesuai bahasa)", "Country (translated name)", "País (nombre traducido)"),
  c_kat  = T3("Kategori", "Category", "Categoría"),
  c_induk = T3("Termasuk dalam agregat", "Included in aggregate", "Incluido en agregado"),
  c_tahun = T3("Tahun", "Year", "Año"),
  c_jumlah = T3("Jumlah turis", "Number of tourists", "Número de turistas"),
  c_perub = T3("Perubahan tahunan (%)", "Annual change (%)", "Variación anual (%)"),
  t_gmin = T3("Gerai (min)", "Outlets (min)", "Locales (mín.)"),
  t_gmax = T3("Gerai (maks)", "Outlets (max)", "Locales (máx.)"),
  t_pmin = T3("Pertumbuhan min (%)", "Growth min (%)", "Crecimiento mín. (%)"),
  t_pmax = T3("Pertumbuhan maks (%)", "Growth max (%)", "Crecimiento máx. (%)"),
  t_wil  = T3("Wilayah konsentrasi utama", "Main concentration area", "Zona de mayor concentración"),
  t_cat  = T3("Perkembangan sertifikasi dan ekosistem", "Certification and ecosystem developments", "Evolución de la certificación y del ecosistema"),
  d_kota = T3("Kota", "City", "Ciudad"),
  d_nama = T3("Nama usaha", "Business name", "Nombre del negocio"),
  d_jenis = T3("Jenis usaha", "Business type", "Tipo de negocio"),
  d_status = T3("Status halal", "Halal status", "Estado halal"),
  d_alk  = T3("Alkohol", "Alcohol", "Alcohol"),
  d_masakan = T3("Masakan atau layanan", "Cuisine or service", "Cocina o servicio"),
  d_tingkat = T3("Tingkat harga", "Price level", "Nivel de precio"),
  d_harga = T3("Estimasi harga", "Estimated price", "Precio estimado"),
  d_alamat = T3("Alamat", "Address", "Dirección"),
  d_note = T3("Nama usaha dan alamat ditampilkan seperti aslinya; jenis usaha, masakan, dan harga mengikuti bahasa yang dipilih.",
              "Business names and addresses are shown as in the original; business type, cuisine and price follow the selected language.",
              "Los nombres y direcciones de los negocios se muestran como en el original; el tipo de negocio, la cocina y el precio siguen el idioma elegido."),
  
  # ---- deskriptif dan plot
  f_year    = T3("Tahun (tekan play untuk animasi)", "Year (press play to animate)", "Año (pulsa play para animar)"),
  f_topn    = T3("Tampilkan N negara teratas", "Show top N countries", "Mostrar los N países principales"),
  f_mink    = T3("Minimal jumlah turis (ribu)", "Minimum number of tourists (thousand)", "Mínimo de turistas (miles)"),
  f_rng     = T3("Rentang tahun untuk tren dan kawasan", "Year range for trend and regions", "Rango de años para tendencia y regiones"),
  f_catrank = T3("Kategori yang ditampilkan", "Categories shown", "Categorías mostradas"),
  d_k1_n    = T3("Sumber: INE Frontur", "Source: INE Frontur", "Fuente: INE Frontur"),
  d_k2_l    = T3("Dibanding %s", "Compared with %s", "Frente a %s"),
  d_k2_n    = T3("Perubahan tahunan jumlah turis", "Annual change in tourists", "Variación anual de turistas"),
  d_k3_l    = T3("Porsi tiga negara teratas", "Share of top three countries", "Peso de los tres países principales"),
  d_k1_l    = T3("Turis asing di Spanyol, %s", "Foreign tourists in Spain, %s", "Turistas extranjeros en España, %s"),
  ttl_rank  = T3("Negara asal terbesar", "Largest source countries", "Principales países de origen"),
  ttl_trend = T3("Tren negara atau kelompok terpilih", "Trend for the selected country or group", "Tendencia del país o grupo elegido"),
  ent       = T3("Pilih", "Select", "Elegir"),
  trend_note = T3("Blok merah muda menandai tahun pandemi (2020-2021).", "The pink block marks the pandemic years (2020-2021).", "El bloque rosa marca los años de pandemia (2020-2021)."),
  ttl_region = T3("Porsi kawasan asal", "Share by region of origin", "Peso por región de origen"),
  ttl_desc  = T3("Statistik deskriptif jumlah turis per negara", "Descriptive statistics of tourists per country", "Estadísticos descriptivos de turistas por país"),
  desc_note = T3("Dihitung dari baris berkategori Negara pada tahun terpilih, dengan batas minimal turis dari filter. Total, Negara Nordik, dan kelompok 'lainnya' tidak ikut dihitung.",
                 "Computed from rows in the Country category for the selected year, using the minimum-tourists filter. Total, Nordic countries and 'rest of' groups are not included.",
                 "Calculado con las filas de la categoría País del año elegido, aplicando el filtro de mínimo de turistas. No incluye el total, los países nórdicos ni los grupos 'resto de'."),
  s_measure = T3("Ukuran", "Measure", "Medida"),
  s_value   = T3("Nilai", "Value", "Valor"),
  s_note    = T3("Keterangan", "Note", "Nota"),
  s_n       = T3("Banyak negara", "Number of countries", "Número de países"),
  s_mean    = T3("Rata-rata", "Mean", "Media"),
  s_median  = T3("Median", "Median", "Mediana"),
  s_sd      = T3("Simpangan baku", "Standard deviation", "Desviación típica"),
  s_min     = T3("Minimum", "Minimum", "Mínimo"),
  s_max     = T3("Maksimum", "Maximum", "Máximo"),
  
  # ---- wisatawan muslim
  mk1_l = T3("Peringkat Spanyol di GMTI 2026", "Spain's rank in GMTI 2026", "Puesto de España en el GMTI 2026"),
  mk1_n = T3("Skor %s dari 100, peringkat 7 di antara destinasi non-OIC", "Score %s out of 100, 7th among non-OIC destinations", "Puntuación %s de 100, 7.º entre destinos no OCI"),
  of    = T3("dari", "of", "de"),
  mk2_v = T3("2,4 - 2,5 juta", "2.4 - 2.5 million", "2,4 - 2,5 millones"),
  mk2_l = T3("Perkiraan penduduk Muslim di Spanyol", "Estimated Muslim population in Spain", "Población musulmana estimada en España"),
  mk2_n = T3("Sekitar 5% penduduk, 2024-2025 (CEU CEFAS)", "About 5% of the population, 2024-2025 (CEU CEFAS)", "Alrededor del 5% de la población, 2024-2025 (CEU CEFAS)"),
  mk3_v = T3("176 juta", "176 million", "176 millones"),
  mk3_l = T3("Kedatangan wisatawan Muslim dunia, 2024", "Global Muslim traveller arrivals, 2024", "Llegadas mundiales de viajeros musulmanes, 2024"),
  mk3_n = T3("Naik 25% dari 2023 (GMTI 2025)", "Up 25% from 2023 (GMTI 2025)", "Un 25% más que en 2023 (GMTI 2025)"),
  ttl_mneg  = T3("Turis dari negara mayoritas Muslim, 2016-2025 (INE)", "Tourists from Muslim-majority countries, 2016-2025 (INE)", "Turistas de países de mayoría musulmana, 2016-2025 (INE)"),
  ttl_mdun  = T3("Kedatangan wisatawan Muslim dunia (juta orang)", "Global Muslim traveller arrivals (million people)", "Llegadas mundiales de viajeros musulmanes (millones)"),
  ttl_read  = T3("Cara membaca", "How to read this", "Cómo leerlo"),
  read1 = T3("INE hanya mencatat negara tempat tinggal turis, bukan agamanya. Turki, Arab Saudi, dan UEA dipakai sebagai gambaran kasar karena dicatat tersendiri oleh INE.",
             "INE only records the country of residence of tourists, not their religion. Turkey, Saudi Arabia and the UAE are used as a rough proxy because INE reports them separately.",
             "El INE solo registra el país de residencia de los turistas, no su religión. Turquía, Arabia Saudí y EAU se usan como aproximación porque el INE los registra por separado."),
  read2 = T3("Indonesia, Malaysia, Maroko, dan negara lain tidak dipisahkan dan masuk ke kelompok 'Dunia lainnya'. Angka dunia di sebelah kanan berasal dari laporan GMTI dan berupa perkiraan, bukan hitungan pasti.",
             "Indonesia, Malaysia, Morocco and other countries are not separated and fall into 'Rest of world'. The global figures on the right come from GMTI reports and are estimates, not exact counts.",
             "Indonesia, Malasia, Marruecos y otros países no se separan y entran en 'Resto del mundo'. Las cifras mundiales de la derecha proceden de los informes GMTI y son estimaciones, no recuentos exactos."),
  p2024 = T3("2024", "2024", "2024"),
  p2025 = T3("2025 (perkiraan)", "2025 (estimate)", "2025 (estimación)"),
  p2030 = T3("2030 (proyeksi)", "2030 (projection)", "2030 (proyección)"),
  y_arr = T3("Juta kedatangan", "Million arrivals", "Millones de llegadas"),
  
  # ---- restoran halal
  r_tab1 = T3("Tren nasional 2016-2025", "National trend 2016-2025", "Tendencia nacional 2016-2025"),
  r_tab2 = T3("Direktori usaha halal", "Halal business directory", "Directorio de negocios halal"),
  r_tab3 = T3("Peta OpenStreetMap", "OpenStreetMap map", "Mapa de OpenStreetMap"),
  t1_l = T3("Estimasi gerai halal, %s", "Estimated halal outlets, %s", "Locales halal estimados, %s"),
  t1_n = T3("Dari %s - %s pada %s", "From %s - %s in %s", "Desde %s - %s en %s"),
  t2_l = T3("Kenaikan gerai halal", "Increase in halal outlets", "Aumento de locales halal"),
  t2_v = T3("%s kali", "%s times", "%s veces"),
  t2_n = T3("Nilai tengah %s ke %s", "Midpoint %s to %s", "Valor medio de %s a %s"),
  t3_l = T3("Pertumbuhan industri, %s", "Industry growth, %s", "Crecimiento del sector, %s"),
  t3_n = T3("Estimasi dari data kelompok", "Estimate from the group's data", "Estimación a partir de los datos del grupo"),
  ttl_gerai = T3("Estimasi jumlah gerai halal di Spanyol", "Estimated number of halal outlets in Spain", "Número estimado de locales halal en España"),
  ttl_idx   = T3("Gerai halal dan jumlah turis (2016 = 100)", "Halal outlets and tourist numbers (2016 = 100)", "Locales halal y número de turistas (2016 = 100)"),
  ttl_yr    = T3("Perkembangan tiap tahun", "Year-by-year development", "Evolución año a año"),
  y_gerai   = T3("Estimasi jumlah gerai", "Estimated number of outlets", "Número estimado de locales"),
  cap_gerai = T3("Garis = nilai tengah, area = rentang estimasi, blok merah muda = tahun pandemi",
                 "Line = midpoint, area = estimate range, pink block = pandemic years",
                 "Línea = valor medio, área = rango estimado, bloque rosa = años de pandemia"),
  s_gerai   = T3("Gerai halal (estimasi)", "Halal outlets (estimate)", "Locales halal (estimación)"),
  s_turis   = T3("Turis asing", "Foreign tourists", "Turistas extranjeros"),
  y_idx     = T3("Indeks (2016 = 100)", "Index (2016 = 100)", "Índice (2016 = 100)"),
  yr_est    = T3("Estimasi gerai", "Estimated outlets", "Locales estimados"),
  yr_gr     = T3("Pertumbuhan", "Growth", "Crecimiento"),
  yr_to     = T3("sampai", "to", "a"),
  yr_wil    = T3("Wilayah konsentrasi", "Concentration area", "Zona de concentración"),
  yr_cat    = T3("Catatan", "Notes", "Notas"),
  r_city    = T3("Kota", "City", "Ciudad"),
  r_cert    = T3("Hanya yang tersertifikasi halal resmi", "Officially halal-certified only", "Solo con certificación halal oficial"),
  rk1_l = T3("Usaha dalam daftar", "Businesses in the list", "Negocios en la lista"),
  rk1_n = T3("%s kota", "%s cities", "%s ciudades"),
  rk2_l = T3("Tersertifikasi halal resmi", "Officially halal-certified", "Con certificación halal oficial"),
  rk2_n = T3("%s usaha", "%s businesses", "%s negocios"),
  rk3_l = T3("Masih menyediakan alkohol", "Still serve alcohol", "Aún sirven alcohol"),
  rk3_n = T3("Berstatus ramah Muslim dengan menu halal", "Muslim-friendly status with a halal menu", "Estado apto para musulmanes con menú halal"),
  rk4_l = T3("Tingkat harga terbanyak", "Most common price level", "Nivel de precio más frecuente"),
  rk4_n = T3("Menurut direktori", "According to the directory", "Según el directorio"),
  ttl_map   = T3("Sebaran usaha halal per kota", "Distribution of halal businesses by city", "Distribución de negocios halal por ciudad"),
  map_note  = T3("Titik peta adalah pusat kota. Tenerife (Kepulauan Canarias) ada di luar tampilan awal, geser peta ke barat daya.",
                 "Map points are city centres. Tenerife (Canary Islands) is outside the initial view; drag the map south-west.",
                 "Los puntos del mapa son centros urbanos. Tenerife (Islas Canarias) queda fuera de la vista inicial; arrastra el mapa hacia el suroeste."),
  r_biz     = T3("usaha", "businesses", "negocios"),
  ttl_kota  = T3("Jumlah usaha per kota", "Businesses per city", "Negocios por ciudad"),
  y_biz     = T3("Jumlah usaha dalam daftar", "Number of businesses in the list", "Número de negocios en la lista"),
  ttl_status = T3("Status halal", "Halal status", "Estado halal"),
  ttl_harga = T3("Tingkat harga", "Price level", "Nivel de precio"),
  ttl_mas   = T3("Unsur masakan yang sering muncul", "Cuisine elements that appear often", "Elementos de cocina frecuentes"),
  y_n       = T3("Jumlah usaha", "Number of businesses", "Número de negocios"),
  cap_harga = T3("Tingkat harga mengikuti tanda euro di direktori", "Price level follows the euro signs in the directory", "El nivel de precio sigue los signos de euro del directorio"),
  y_mas     = T3("Jumlah usaha yang menyebut unsur ini", "Businesses mentioning this element", "Negocios que mencionan este elemento"),
  ttl_list  = T3("Daftar usaha", "List of businesses", "Lista de negocios"),
  o_note    = T3("Data OpenStreetMap diisi relawan, jadi angkanya adalah yang tercatat di peta, bukan jumlah sebenarnya.",
                 "OpenStreetMap data is filled in by volunteers, so the numbers are what is recorded on the map, not the true totals.",
                 "Los datos de OpenStreetMap los introducen voluntarios, así que las cifras son lo registrado en el mapa, no los totales reales."),
  ok1_l = T3("Restoran halal tercatat", "Halal restaurants recorded", "Restaurantes halal registrados"),
  ok2_l = T3("Porsi dari seluruh tempat makan tercatat", "Share of all recorded eateries", "Proporción de todos los locales de comida registrados"),
  ok2_n = T3("%s tempat makan di OpenStreetMap", "%s eateries on OpenStreetMap", "%s locales de comida en OpenStreetMap"),
  ok3_l = T3("Ditandai hanya halal", "Tagged halal-only", "Etiquetados solo halal"),
  ok3_n = T3("Sisanya menyediakan pilihan halal", "The rest offer halal options", "El resto ofrece opciones halal"),
  ttl_omap  = T3("Restoran halal yang tercatat di OpenStreetMap", "Halal restaurants recorded on OpenStreetMap", "Restaurantes halal registrados en OpenStreetMap"),
  omap_note = T3("Lingkaran bernomor adalah kumpulan titik yang berdekatan. Zoom atau ketuk untuk melihat tiap restoran.",
                 "Numbered circles are clusters of nearby points. Zoom or tap to see each restaurant.",
                 "Los círculos numerados agrupan puntos cercanos. Haz zoom o toca para ver cada restaurante."),
  ttl_oporsi = T3("Porsi restoran halal per kota", "Share of halal restaurants by city", "Proporción de restaurantes halal por ciudad"),
  ttl_otbl  = T3("Daftar restoran (OpenStreetMap)", "List of restaurants (OpenStreetMap)", "Lista de restaurantes (OpenStreetMap)"),
  o_unnamed = T3("(tanpa nama)", "(no name)", "(sin nombre)"),
  o_cuisine = T3("Masakan", "Cuisine", "Cocina"),
  o_name    = T3("Nama", "Name", "Nombre"),
  o_type    = T3("Jenis", "Type", "Tipo"),
  o_tag     = T3("Tanda halal", "Halal tag", "Etiqueta halal"),
  o_street  = T3("Jalan", "Street", "Calle"),
  o_number  = T3("Nomor", "Number", "Número"),
  o_legend  = T3("Tanda halal", "Halal tag", "Etiqueta halal"),
  y_oporsi  = T3("Porsi restoran halal (%)", "Share of halal restaurants (%)", "Proporción de restaurantes halal (%)"),
  o_of      = T3("dari", "of", "de"),
  
  # ---- regresi
  reg_set  = T3("Pengaturan model", "Model settings", "Configuración del modelo"),
  reg_type = T3("Jenis model", "Model type", "Tipo de modelo"),
  reg_m1   = T3("Satu negara: jumlah turis ~ tahun", "Single country: tourists ~ year", "Un país: turistas ~ año"),
  reg_m2   = T3("Negara utama: log(jumlah turis) ~ tahun + negara", "Main countries: log(tourists) ~ year + country", "Países principales: log(turistas) ~ año + país"),
  reg_m3   = T3("Nasional: gerai halal ~ jumlah turis", "National: halal outlets ~ tourists", "Nacional: locales halal ~ turistas"),
  reg_ent  = T3("Negara atau kelompok", "Country or group", "País o grupo"),
  reg_min  = T3("Minimal rata-rata turis per negara (ribu)", "Minimum average tourists per country (thousand)", "Mínimo medio de turistas por país (miles)"),
  reg_rng  = T3("Rentang tahun data", "Data year range", "Rango de años de los datos"),
  reg_alpha = T3("Taraf signifikansi (alfa)", "Significance level (alpha)", "Nivel de significación (alfa)"),
  reg_covid = T3("Kecualikan 2020 dan 2021 (tahun pandemi)", "Exclude 2020 and 2021 (pandemic years)", "Excluir 2020 y 2021 (años de pandemia)"),
  reg_help = T3("Pada 2020 jumlah turis anjlok sekitar %s%%. Jika tahun pandemi ikut dihitung, garis tren menjadi kurang bermakna. Hasil berubah saat opsi atau rentang tahun diganti, jadi sebutkan pilihanmu saat presentasi.",
                "In 2020 tourist numbers fell by about %s%%. If the pandemic years are included, the trend line becomes less meaningful. Results change when the option or the year range changes, so state your choice in the presentation.",
                "En 2020 los turistas cayeron cerca de un %s%%. Si se incluyen los años de pandemia, la línea de tendencia pierde sentido. Los resultados cambian al modificar la opción o el rango de años, así que indica tu elección en la presentación."),
  reg_sum  = T3("Ringkasan model", "Model summary", "Resumen del modelo"),
  reg_read = T3("Cara membaca hasil", "How to read the results", "Cómo leer los resultados"),
  reg_few  = T3("Data kurang dari 3 tahun untuk pilihan ini.", "Fewer than 3 years of data for this selection.", "Menos de 3 años de datos para esta selección."),
  reg_few2 = T3("Data tidak cukup (perlu minimal 2 tahun dan 2 negara dengan data lengkap). Longgarkan filter.",
                "Not enough data (needs at least 2 years and 2 countries with complete data). Relax the filters.",
                "Datos insuficientes (se necesitan al menos 2 años y 2 países con datos completos). Relaja los filtros."),
  reg_pool_title = T3("Negara dan kelompok utama dengan data lengkap", "Main countries and groups with complete data", "Países y grupos principales con datos completos"),
  reg_y_log  = T3("Juta turis (skala log)", "Million tourists (log scale)", "Millones de turistas (escala log)"),
  reg_g_x    = T3("Juta turis asing", "Million foreign tourists", "Millones de turistas extranjeros"),
  reg_g_y    = T3("Estimasi gerai halal (nilai tengah)", "Estimated halal outlets (midpoint)", "Locales halal estimados (valor medio)"),
  reg_g_t    = T3("Gerai halal dan jumlah turis, per tahun", "Halal outlets and tourists, by year", "Locales halal y turistas, por año"),
  sig_yes = T3("signifikan pada taraf %s%% (p = %s)", "significant at the %s%% level (p = %s)", "significativo al nivel del %s%% (p = %s)"),
  sig_no  = T3("tidak signifikan pada taraf %s%% (p = %s)", "not significant at the %s%% level (p = %s)", "no significativo al nivel del %s%% (p = %s)"),
  sig_na  = T3("uji signifikansinya tidak dapat dihitung", "the significance test could not be computed", "no se pudo calcular la prueba de significación"),
  dir_up  = T3("naik", "increases", "aumenta"),
  dir_dn  = T3("turun", "decreases", "disminuye"),
  ri_single = T3("Berdasarkan %s tahun data, jumlah turis %s sekitar %s orang per tahun. Pengaruh tahun %s. R-kuadrat = %s.",
                 "Based on %s years of data, the number of tourists %s by about %s people per year. The effect of year is %s. R-squared = %s.",
                 "Con %s años de datos, el número de turistas %s en torno a %s personas por año. El efecto del año es %s. R cuadrado = %s."),
  ri_pooled = T3("Setelah memperhitungkan perbedaan antarnegara (%s negara atau kelompok dengan data lengkap), jumlah turis rata-rata %s sekitar %s%% per tahun. Pengaruh tahun %s. R-kuadrat = %s. Model memakai logaritma sehingga koefisien dibaca sebagai persentase perubahan.",
                 "After accounting for differences between countries (%s countries or groups with complete data), the number of tourists on average %s by about %s%% per year. The effect of year is %s. R-squared = %s. The model uses logarithms, so the coefficient reads as a percentage change.",
                 "Tras tener en cuenta las diferencias entre países (%s países o grupos con datos completos), el número de turistas %s de media un %s%% anual. El efecto del año es %s. R cuadrado = %s. El modelo usa logaritmos, así que el coeficiente se lee como variación porcentual."),
  ri_gerai = T3("Setiap tambahan 1 juta turis asing berkaitan dengan tambahan sekitar %s gerai halal (estimasi, %s tahun data). Hubungan ini %s. R-kuadrat = %s. Keduanya sama-sama naik seiring waktu, jadi ini hubungan statistik saja, bukan bukti bahwa turis menyebabkan bertambahnya gerai.",
                "Each additional 1 million foreign tourists is associated with about %s more halal outlets (estimate, %s years of data). This relationship is %s. R-squared = %s. Both rise over time, so this is a statistical association only, not proof that tourists cause more outlets.",
                "Cada millón adicional de turistas extranjeros se asocia con unos %s locales halal más (estimación, %s años de datos). Esta relación es %s. R cuadrado = %s. Ambos crecen con el tiempo, así que es solo una asociación estadística, no prueba de que los turistas causen más locales."),
  ri_excl = T3(" Tahun pandemi 2020-2021 dikeluarkan dari perhitungan.", " The pandemic years 2020-2021 are excluded from the calculation.", " Los años de pandemia 2020-2021 se excluyen del cálculo."),
  ri_incl = T3(" Tahun pandemi 2020-2021 ikut dihitung, sehingga hasilnya sangat dipengaruhi anjloknya turis saat itu.",
               " The pandemic years 2020-2021 are included, so the result is strongly affected by the collapse in tourists at that time.",
               " Los años de pandemia 2020-2021 están incluidos, así que el resultado depende mucho del desplome de turistas en ese momento."),
  
  
  # ---- peluang bisnis
  m_biz = T3("Peluang bisnis", "Business opportunities", "Oportunidades de negocio"),
  biz_missing = T3("Berkas peluang_bisnis_wisata_halal_spanyol.csv tidak ditemukan. Letakkan di folder yang sama dengan app.R.",
                   "peluang_bisnis_wisata_halal_spanyol.csv was not found. Place it in the same folder as app.R.",
                   "No se encontró peluang_bisnis_wisata_halal_spanyol.csv. Colócalo en la misma carpeta que app.R."),
  biz_banner = T3("Peluang disusun kelompok dari temuan dashboard ini. Tingkat potensi adalah penilaian kelompok, bukan hasil perhitungan.",
                  "Opportunities were drawn up by the group from this dashboard's findings. The potential level is the group's judgement, not a computed result.",
                  "Las oportunidades las elaboró el grupo a partir de los hallazgos de este panel. El nivel de potencial es una valoración del grupo, no un resultado calculado."),
  biz_min = T3("Minimal tingkat potensi (1 = Sedang, 2 = Sedang-Tinggi, 3 = Tinggi)",
               "Minimum potential level (1 = Medium, 2 = Medium-high, 3 = High)",
               "Nivel mínimo de potencial (1 = Media, 2 = Media-alta, 3 = Alta)"),
  biz_k1_l = T3("Ide bisnis dalam filter", "Business ideas in filter", "Ideas de negocio en el filtro"),
  biz_k1_n = T3("Dari total %s ide", "Out of %s ideas in total", "De un total de %s ideas"),
  biz_k2_l = T3("Potensi Tinggi", "High potential", "Potencial alto"),
  biz_k2_n = T3("Skor 3 dari 3", "Score 3 out of 3", "Puntuación 3 de 3"),
  biz_k3_l = T3("Potensi Sedang-Tinggi", "Medium-high potential", "Potencial medio-alto"),
  biz_k3_n = T3("Skor 2 dari 3", "Score 2 out of 3", "Puntuación 2 de 3"),
  biz_k4_l = T3("Angka di tabel peluang yang cocok dengan data", "Figures in the opportunity table that match the data", "Cifras de la tabla de oportunidades que coinciden con los datos"),
  biz_k4_n = T3("Lihat tabel verifikasi di bawah", "See the verification table below", "Consulta la tabla de verificación más abajo"),
  biz_t_rank = T3("Peringkat ide menurut tingkat potensi", "Ideas ranked by potential level", "Ideas ordenadas por nivel de potencial"),
  biz_t_count = T3("Jumlah ide per tingkat potensi", "Number of ideas per potential level", "Número de ideas por nivel de potencial"),
  biz_y_pot = T3("Tingkat potensi", "Potential level", "Nivel de potencial"),
  biz_y_n = T3("Jumlah ide", "Number of ideas", "Número de ideas"),
  biz_t_pick = T3("Kartu peluang", "Opportunity card", "Ficha de oportunidad"),
  biz_pick = T3("Pilih ide bisnis", "Choose a business idea", "Elige una idea de negocio"),
  biz_f_masalah = T3("Masalah yang diselesaikan", "Problem solved", "Problema que resuelve"),
  biz_f_target = T3("Target pasar", "Target market", "Mercado objetivo"),
  biz_f_model = T3("Model pendapatan", "Revenue model", "Modelo de ingresos"),
  biz_f_alasan = T3("Alasan ada peluang (berdasarkan data)", "Why there is an opportunity (based on data)", "Por qué hay oportunidad (según los datos)"),
  biz_f_potensi = T3("Tingkat potensi", "Potential level", "Nivel de potencial"),
  biz_f_risiko = T3("Risiko utama", "Main risk", "Riesgo principal"),
  biz_f_langkah = T3("Langkah awal", "First step", "Primer paso"),
  biz_c_no = T3("No", "No", "N.º"),
  biz_c_ide = T3("Ide bisnis", "Business idea", "Idea de negocio"),
  biz_t_cek = T3("Verifikasi: angka di tabel peluang vs data dashboard", "Verification: figures in the opportunity table vs dashboard data", "Verificación: cifras de la tabla de oportunidades frente a los datos del panel"),
  biz_cek_note = T3("Kolom 'Dihitung dashboard' dihitung ulang dari data INE, tren gerai, dan direktori yang dimuat dashboard ini. Selisih di bawah 3% dianggap cocok karena tabel peluang memakai angka 'sekitar'; jumlah usaha harus persis sama. Jika ada yang berbeda, periksa kembali sebelum presentasi.",
                    "The 'Computed by dashboard' column is recalculated from the INE data, outlet trend and directory loaded in this dashboard. A difference under 3% counts as a match because the opportunity table uses 'about' figures; business counts must match exactly. If anything differs, check it before presenting.",
                    "La columna 'Calculado por el panel' se recalcula con los datos del INE, la tendencia de locales y el directorio cargados en este panel. Una diferencia inferior al 3% cuenta como coincidencia porque la tabla usa cifras 'aproximadas'; los recuentos de negocios deben coincidir exactamente. Si algo difiere, revísalo antes de presentar."),
  biz_c_ind = T3("Indikator", "Indicator", "Indicador"),
  biz_c_klaim = T3("Di tabel peluang", "In opportunity table", "En la tabla de oportunidades"),
  biz_c_hitung = T3("Dihitung dashboard", "Computed by dashboard", "Calculado por el panel"),
  biz_c_status = T3("Status", "Status", "Estado"),
  biz_ok = T3("Cocok", "Match", "Coincide"),
  biz_diff = T3("Berbeda", "Differs", "Difiere"),
  biz_t_tbl = T3("Daftar peluang bisnis", "List of business opportunities", "Lista de oportunidades de negocio"),
  ck_n = T3("Usaha dalam direktori", "Businesses in directory", "Negocios en el directorio"),
  ck_cert = T3("Tersertifikasi halal penuh", "Fully halal-certified", "Con certificación halal completa"),
  ck_muslim = T3("Hanya ramah Muslim", "Muslim-friendly only", "Solo aptos para musulmanes"),
  ck_mid = T3("Usaha tingkat harga menengah", "Mid-price businesses", "Negocios de precio medio"),
  ck_andalu = T3("Usaha di Andalucia", "Businesses in Andalucia", "Negocios en Andalucía"),
  ck_madrid = T3("Usaha di Comunidad de Madrid", "Businesses in Comunidad de Madrid", "Negocios en la Comunidad de Madrid"),
  ck_catal = T3("Usaha di Cataluna", "Businesses in Cataluna", "Negocios en Cataluña"),
  ck_turki = T3("Kenaikan turis Turki 2019-2025 (%)", "Rise in Turkish tourists 2019-2025 (%)", "Aumento de turistas turcos 2019-2025 (%)"),
  ck_saudi = T3("Kenaikan turis Arab Saudi 2019-2025 (%)", "Rise in Saudi tourists 2019-2025 (%)", "Aumento de turistas saudíes 2019-2025 (%)"),
  ck_s19 = T3("Porsi Turki + Arab Saudi + UEA, 2019 (%)", "Share of Turkey + Saudi Arabia + UAE, 2019 (%)", "Peso de Turquía + Arabia Saudí + EAU, 2019 (%)"),
  ck_s25 = T3("Porsi Turki + Arab Saudi + UEA, 2025 (%)", "Share of Turkey + Saudi Arabia + UAE, 2025 (%)", "Peso de Turquía + Arabia Saudí + EAU, 2025 (%)"),
  ck_tot25 = T3("Total turis asing 2025 (juta)", "Total foreign tourists 2025 (million)", "Total de turistas extranjeros 2025 (millones)"),
  ck_sa22 = T3("Turis Arab Saudi 2022 (ribu)", "Saudi tourists 2022 (thousand)", "Turistas saudíes 2022 (miles)"),
  ck_sa24 = T3("Turis Arab Saudi 2024 (ribu)", "Saudi tourists 2024 (thousand)", "Turistas saudíes 2024 (miles)"),
  ck_ua22 = T3("Turis UEA 2022 (ribu)", "UAE tourists 2022 (thousand)", "Turistas de EAU 2022 (miles)"),
  ck_ua24 = T3("Turis UEA 2024 (ribu)", "UAE tourists 2024 (thousand)", "Turistas de EAU 2024 (miles)"),
  ck_g16a = T3("Estimasi gerai halal 2016 (min)", "Estimated halal outlets 2016 (min)", "Locales halal estimados 2016 (mín.)"),
  ck_g16b = T3("Estimasi gerai halal 2016 (maks)", "Estimated halal outlets 2016 (max)", "Locales halal estimados 2016 (máx.)"),
  ck_g25a = T3("Estimasi gerai halal 2025 (min)", "Estimated halal outlets 2025 (min)", "Locales halal estimados 2025 (mín.)"),
  ck_g25b = T3("Estimasi gerai halal 2025 (maks)", "Estimated halal outlets 2025 (max)", "Locales halal estimados 2025 (máx.)"),
  cat_h7 = T3("Peluang bisnis", "Business opportunities", "Oportunidades de negocio"),
  cat_p12 = T3("Berkas peluang_bisnis_wisata_halal_spanyol.csv memuat %s ide bisnis yang disusun kelompok dari temuan dashboard. Tingkat potensi (Sedang, Sedang-Tinggi, Tinggi) adalah penilaian kelompok, bukan hasil perhitungan. Angka pada kolom alasan dicek ulang terhadap data dashboard di tabel verifikasi pada menu Peluang bisnis.",
               "The file peluang_bisnis_wisata_halal_spanyol.csv holds %s business ideas drawn up by the group from the dashboard's findings. The potential level (Medium, Medium-high, High) is the group's judgement, not a computed result. Figures in the reasons column are re-checked against dashboard data in the verification table in the Business opportunities menu.",
               "El archivo peluang_bisnis_wisata_halal_spanyol.csv recoge %s ideas de negocio elaboradas por el grupo a partir de los hallazgos del panel. El nivel de potencial (Media, Media-alta, Alta) es una valoración del grupo, no un resultado calculado. Las cifras de la columna de razones se verifican con los datos del panel en la tabla de verificación del menú Oportunidades de negocio."),
  
  # ---- tambahan tampilan baru (header, aksesibilitas, peluang bisnis)
  a11y_t     = T3("Aksesibilitas layar", "Screen accessibility", "Accesibilidad de pantalla"),
  a11y_hc    = T3("Kontras tinggi", "High contrast", "Alto contraste"),
  a11y_cb    = T3("Ramah buta warna", "Colour-blind friendly", "Apto para daltónicos"),
  a11y_reset = T3("Atur ulang tampilan", "Reset display", "Restablecer pantalla"),
  lang_t     = T3("Pilih bahasa", "Choose language", "Elegir idioma"),
  sub_lit    = T3("Bukti dari literatur ilmiah yang mendasari isu ini.", "Evidence from the academic literature behind this issue.", "Evidencia de la literatura académica que respalda este tema."),
  sub_data   = T3("Tabel data mentah yang dipakai dashboard, lengkap dengan filter dan unduhan.", "The raw data tables used by the dashboard, with filters and downloads.", "Las tablas de datos originales del panel, con filtros y descargas."),
  sub_desk   = T3("Peringkat negara asal, tren, porsi kawasan, dan statistik deskriptif.", "Source-country ranking, trends, regional shares and descriptive statistics.", "Ranking de países de origen, tendencias, peso regional y estadísticos descriptivos."),
  sub_muslim = T3("Gambaran kasar wisatawan Muslim ke Spanyol dan posisi Spanyol di GMTI.", "A rough picture of Muslim travellers to Spain and Spain's place in the GMTI.", "Una imagen aproximada de los viajeros musulmanes a España y su posición en el GMTI."),
  sub_resto  = T3("Tren gerai halal, direktori usaha di 15 kota, dan peta OpenStreetMap.", "Halal outlet trend, a 15-city business directory and the OpenStreetMap map.", "Tendencia de locales halal, directorio de 15 ciudades y mapa de OpenStreetMap."),
  sub_biz    = T3("Ide bisnis yang menjawab masalah data, disusun sebagai kartu yang mudah dibaca.", "Business ideas that answer the problems in the data, laid out as easy-to-read cards.", "Ideas de negocio que responden a los problemas de los datos, presentadas como fichas fáciles de leer."),
  sub_reg    = T3("Model regresi tren turis dan hubungan gerai halal dengan jumlah turis.", "Regression models for tourist trends and the link between halal outlets and tourists.", "Modelos de regresión de la tendencia turística y la relación entre locales halal y turistas."),
  sub_cat    = T3("Sumber, cara hitung, dan keterbatasan data.", "Sources, methods and data limitations.", "Fuentes, métodos y limitaciones de los datos."),
  biz_intro_k = T3("Dari temuan data ke solusi nyata", "From data findings to real solutions", "De los hallazgos de datos a soluciones reales"),
  biz_intro_h = T3("Peluang bisnis halal yang menjawab masalah di data", "Halal business opportunities that answer the problems in the data", "Oportunidades de negocio halal que responden a los problemas de los datos"),
  biz_card_tag = T3("Peluang %s", "Opportunity %s", "Oportunidad %s"),
  biz_t_cards = T3("Kartu peluang bisnis", "Business opportunity cards", "Fichas de oportunidades de negocio"),
  
  src_title  = T3("Buka sumber data asli", "Open original data sources", "Abrir fuentes de datos originales"),
  src_sub    = T3("Sumber resmi yang dipakai dashboard", "Official sources used by the dashboard", "Fuentes oficiales que usa el panel"),
  src_ine    = T3("INE: data turis asing (tabel 23984)", "INE: foreign tourist data (table 23984)", "INE: datos de turistas extranjeros (tabla 23984)"),
  src_halal  = T3("Instituto Halal: sertifikat halal", "Instituto Halal: halal certificates", "Instituto Halal: certificados halal"),
  
  # ---- catatan
  cat_h1 = T3("Data wisatawan", "Tourist data", "Datos de turistas"),
  cat_p1 = T3("Instituto Nacional de Estadistica (INE), Frontur, tabel 23984 'Numero de turistas segun pais de residencia', periode 2016-2025. Satuan: orang. Perubahan tahunan dihitung ulang dari angka mentah, jadi bisa sedikit berbeda dari angka resmi INE bila ada perubahan klasifikasi.",
              "Instituto Nacional de Estadística (INE), Frontur, table 23984 'Número de turistas según país de residencia', 2016-2025. Unit: people. Annual change is recomputed from raw figures, so it may differ slightly from official INE figures when classifications change.",
              "Instituto Nacional de Estadística (INE), Frontur, tabla 23984 'Número de turistas según país de residencia', 2016-2025. Unidad: personas. La variación anual se recalcula a partir de las cifras brutas, por lo que puede diferir ligeramente de las cifras oficiales si cambian las clasificaciones."),
  cat_p2 = T3("Rusia dicatat terpisah sampai 2022 dan kosong sejak 2023 karena dimasukkan INE ke 'Eropa lainnya'. Negara yang sudah termasuk agregat tidak boleh dijumlahkan lagi dengan agregatnya: Turki (Eropa lainnya); Argentina, Brasil, Chile, Meksiko, Kanada, Venezuela (Amerika lainnya); Jepang, Tiongkok, Korea, Israel, India, Arab Saudi, Filipina, UEA (Dunia lainnya).",
              "Russia is recorded separately until 2022 and is empty from 2023 because INE moved it into 'Rest of Europe'. Countries already inside an aggregate must not be added again to that aggregate: Turkey (Rest of Europe); Argentina, Brazil, Chile, Mexico, Canada, Venezuela (Rest of Americas); Japan, China, Korea, Israel, India, Saudi Arabia, Philippines, UAE (Rest of world).",
              "Rusia se registra por separado hasta 2022 y queda vacía desde 2023 porque el INE la incluyó en 'Resto de Europa'. Los países ya incluidos en un agregado no deben sumarse de nuevo: Turquía (Resto de Europa); Argentina, Brasil, Chile, México, Canadá, Venezuela (Resto de América); Japón, China, Corea, Israel, India, Arabia Saudí, Filipinas, EAU (Resto del mundo)."),
  cat_h2 = T3("Data konteks wisata Muslim", "Muslim travel context data", "Datos de contexto del turismo musulmán"),
  cat_p3 = T3("Peringkat Spanyol (36 dari 150, skor 53 dari 100, peringkat 7 di antara destinasi non-OIC): Mastercard-CrescentRating Global Muslim Travel Index 2026.",
              "Spain's rank (36 of 150, score 53 out of 100, 7th among non-OIC destinations): Mastercard-CrescentRating Global Muslim Travel Index 2026.",
              "Puesto de España (36 de 150, puntuación 53 de 100, 7.º entre destinos no OCI): Mastercard-CrescentRating Global Muslim Travel Index 2026."),
  cat_p4 = T3("Kedatangan wisatawan Muslim: 176 juta (2024) dan proyeksi 245 juta (2030) dari GMTI 2025; perkiraan 196 juta untuk 2025 dari GMTI 2026. Edisi yang berbeda bisa memakai asumsi berbeda.",
              "Muslim traveller arrivals: 176 million (2024) and a projected 245 million (2030) from GMTI 2025; an estimated 196 million for 2025 from GMTI 2026. Different editions may use different assumptions.",
              "Llegadas de viajeros musulmanes: 176 millones (2024) y 245 millones proyectados (2030) según el GMTI 2025; 196 millones estimados para 2025 según el GMTI 2026. Distintas ediciones pueden usar supuestos distintos."),
  cat_p5 = T3("Penduduk Muslim di Spanyol sekitar 2,4 sampai 2,5 juta (sekitar 5%) menurut Observatorio Demografico CEU CEFAS. Lembaga lain memberi angka berbeda, jadi sebutkan sumbernya.",
              "The Muslim population in Spain is about 2.4 to 2.5 million (about 5%) according to the Observatorio Demográfico CEU CEFAS. Other institutions give different figures, so cite the source.",
              "La población musulmana en España ronda los 2,4 a 2,5 millones (cerca del 5%) según el Observatorio Demográfico CEU CEFAS. Otras instituciones dan cifras distintas, así que cita la fuente."),
  cat_h3 = T3("Tren gerai dan direktori usaha halal", "Halal outlet trend and business directory", "Tendencia de locales y directorio de negocios halal"),
  cat_p6 = T3("Disusun kelompok. Estimasi jumlah gerai per tahun berupa rentang (nilai tengah dipakai untuk grafik) dan sumber aslinya belum tertulis di berkas, jadi cantumkan sumbernya saat presentasi.",
              "Compiled by the group. The yearly outlet estimate is a range (the midpoint is used in charts) and the original source is not written in the file, so cite the source in the presentation.",
              "Elaborado por el grupo. La estimación anual de locales es un rango (se usa el valor medio en los gráficos) y la fuente original no figura en el archivo, así que cítala en la presentación."),
  cat_p7 = T3("Direktori memuat 34 usaha di 15 kota dan bukan daftar lengkap semua usaha halal di Spanyol, sehingga tidak boleh dipakai untuk menyimpulkan kota mana yang punya usaha halal terbanyak. Titik peta adalah pusat kota. Nomor telepon dari berkas asli sengaja tidak ditampilkan; periksa alamat dan status halal langsung ke sumbernya sebelum dipakai.",
              "The directory lists 34 businesses in 15 cities and is not a complete list of all halal businesses in Spain, so it must not be used to conclude which city has the most halal businesses. Map points are city centres. Phone numbers from the original file are deliberately not shown; check the address and halal status at the source before use.",
              "El directorio recoge 34 negocios en 15 ciudades y no es una lista completa de los negocios halal de España, por lo que no sirve para concluir qué ciudad tiene más. Los puntos del mapa son centros urbanos. Los teléfonos del archivo original no se muestran a propósito; comprueba la dirección y el estado halal en la fuente antes de usarlos."),
  cat_h4 = T3("Data OpenStreetMap", "OpenStreetMap data", "Datos de OpenStreetMap"),
  cat_p8 = T3("Titik restoran halal diambil lewat Overpass API dari OpenStreetMap (skrip ambil_data_osm.R). Tag diet:halal=yes berarti menyediakan pilihan halal, diet:halal=only berarti hanya halal, dan bukan sertifikat resmi. Data diisi relawan sehingga kelengkapannya berbeda antar kota.",
              "Halal restaurant points were taken through the Overpass API from OpenStreetMap (script ambil_data_osm.R). The tag diet:halal=yes means halal options are offered, diet:halal=only means halal only, and neither is an official certificate. Data is filled in by volunteers, so completeness differs between cities.",
              "Los puntos de restaurantes halal se obtuvieron con la API Overpass de OpenStreetMap (script ambil_data_osm.R). La etiqueta diet:halal=yes indica que hay opciones halal, diet:halal=only que es solo halal, y ninguna es un certificado oficial. Los datos los rellenan voluntarios, por lo que la cobertura varía entre ciudades."),
  cat_p9 = T3("Nama kota dan wilayah ditulis tanpa tanda aksen supaya terbaca benar oleh R.",
              "City and region names are written without accents so that R reads them correctly.",
              "Los nombres de ciudades y regiones se escriben sin acentos para que R los lea correctamente."),
  cat_h5 = T3("Literatur", "Literature", "Literatura"),
  cat_p10 = T3("Daftar %s sumber dari berkas jurnal_wisata_halal.csv, dikumpulkan empat kelompok (Kumpulan 1-4). Statistik topik dihitung dengan pencocokan kata kunci pada judul dan deskripsi, bukan membaca teks lengkap. Deskripsi pada %s sumber diambil dari judul, jadi bukti isinya lebih lemah.",
               "A list of %s sources from jurnal_wisata_halal.csv, collected by four groups (Kumpulan 1-4). Topic statistics are computed by keyword matching on titles and summaries, not by reading the full text. Descriptions for %s sources were taken from the title, so the evidence from their content is weaker.",
               "Lista de %s fuentes del archivo jurnal_wisata_halal.csv, reunidas por cuatro grupos (Kumpulan 1-4). Las estadísticas de temas se calculan por coincidencia de palabras clave en títulos y resúmenes, no leyendo el texto completo. Las descripciones de %s fuentes se tomaron del título, así que la evidencia de su contenido es más débil."),
  cat_h6 = T3("Bahasa dan warna", "Language and colours", "Idioma y colores"),
  cat_p11 = T3("Label, grafik, dan teks interpretasi mengikuti bahasa yang dipilih di kanan atas. Nama negara memakai nama Indonesia, Inggris, atau Spanyol (kolom negara_es dari INE). Nama usaha, alamat, dan judul artikel jurnal tetap seperti aslinya. Warna dasar: Veranda Blue, Sky Cloud, Lychee, Melon, dan Cupid Pink; teks dan garis memakai turunan lebih gelap dari Veranda Blue agar terbaca.",
               "Labels, charts and interpretation text follow the language chosen at the top right. Country names use Indonesian, English or Spanish names (the INE column negara_es). Business names, addresses and journal article titles stay as in the original. Base colours: Veranda Blue, Sky Cloud, Lychee, Melon and Cupid Pink; text and lines use darker shades of Veranda Blue for legibility.",
               "Las etiquetas, gráficos y textos de interpretación siguen el idioma elegido arriba a la derecha. Los nombres de países usan nombres en indonesio, inglés o español (columna negara_es del INE). Los nombres de negocios, las direcciones y los títulos de los artículos se conservan como en el original. Colores base: Veranda Blue, Sky Cloud, Lychee, Melon y Cupid Pink; el texto y las líneas usan tonos más oscuros de Veranda Blue para que se lean bien.")
)

tr <- function(k, lg) {
  v <- TR[[k]]
  if (is.null(v)) return(k)
  unname(v[[lg]])
}

# Terjemahan nilai data (kategori, status, harga, jenis masakan, dst.).
# Kunci = nilai asli di data (bahasa Indonesia).
V3 <- list(
  c("Negara", "Country", "País"),
  c("Total", "Total", "Total"),
  c("Kelompok negara", "Country group", "Grupo de países"),
  c("Tersertifikasi halal resmi", "Officially halal-certified", "Con certificación halal oficial"),
  c("Ramah Muslim (menu halal)", "Muslim-friendly (halal menu)", "Apto para musulmanes (menú halal)"),
  c("Menyediakan alkohol", "Serves alcohol", "Sirve alcohol"),
  c("Bebas alkohol", "Alcohol-free", "Sin alcohol"),
  c("Tidak menyediakan alkohol", "Does not serve alcohol", "No sirve alcohol"),
  c("Murah", "Low", "Económico"),
  c("Menengah", "Medium", "Medio"),
  c("Mahal", "High", "Caro"),
  c("Sedang", "Medium", "Media"),
  c("Sedang-Tinggi", "Medium-high", "Media-alta"),
  c("Tinggi", "High", "Alta"),
  c("Hanya halal", "Halal only", "Solo halal"),
  c("Menyediakan halal", "Offers halal", "Ofrece halal"),
  c("Masakan halal (cuisine)", "Halal cuisine (cuisine tag)", "Cocina halal (etiqueta cuisine)"),
  c("Eropa", "Europe", "Europa"),
  c("Amerika", "Americas", "América"),
  c("Asia, Afrika, dan Oseania", "Asia, Africa and Oceania", "Asia, África y Oceanía"),
  c("Maroko", "Moroccan", "Marroquí"),
  c("Timur Tengah", "Middle Eastern", "Oriente Medio"),
  c("Lebanon", "Lebanese", "Libanesa"),
  c("Persia", "Persian", "Persa"),
  c("India", "Indian", "India"),
  c("Pakistan", "Pakistani", "Pakistaní"),
  c("Malaysia", "Malaysian", "Malasia"),
  c("Mediterania", "Mediterranean", "Mediterránea"),
  c("Spanyol", "Spanish", "Española"),
  c("Andalusia", "Andalusian", "Andaluza"),
  c("Paella", "Paella", "Paella"),
  c("Panggang", "Grilled", "A la parrilla"),
  c("Hotel dan restoran", "Hotel and restaurant", "Hotel y restaurante"),
  c("Katering dan lounge", "Catering and lounge", "Catering y sala VIP"),
  c("Restoran dan kafe", "Restaurants and cafés", "Restaurantes y cafés"),
  c("Andalusia & Timur Tengah", "Andalusian & Middle Eastern", "Andaluza y de Oriente Medio"),
  c("Andalusia-Maroko & Timur Tengah", "Andalusian-Moroccan & Middle Eastern", "Andalusí-marroquí y de Oriente Medio"),
  c("Brunch, Kafe & Kontinental", "Brunch, café & continental", "Brunch, café y continental"),
  c("Falafel & Timur Tengah", "Falafel & Middle Eastern", "Falafel y de Oriente Medio"),
  c("Hotel Bintang 5 & Restoran Mediterania/Internasional", "5-star hotel & Mediterranean/international restaurant", "Hotel de 5 estrellas y restaurante mediterráneo/internacional"),
  c("India & Asia Selatan", "Indian & South Asian", "India y del sur de Asia"),
  c("India & Internasional", "Indian & international", "India e internacional"),
  c("India & Mughlai", "Indian & Mughlai", "India y mogola"),
  c("India & Pakistan", "Indian & Pakistani", "India y pakistaní"),
  c("India Utara", "North Indian", "India del norte"),
  c("Katering Acara, Rombongan Wisata & Korporat", "Event, tour group & corporate catering", "Catering para eventos, grupos turísticos y empresas"),
  c("Lebanon & Timur Tengah", "Lebanese & Middle Eastern", "Libanesa y de Oriente Medio"),
  c("Lebanon / Timur Tengah", "Lebanese / Middle Eastern", "Libanesa / de Oriente Medio"),
  c("Lounge Bandara & Sajian Ringan Halal", "Airport lounge & halal snacks", "Sala de aeropuerto y aperitivos halal"),
  c("Malaysia & Asia Tenggara", "Malaysian & Southeast Asian", "Malasia y del sudeste asiático"),
  c("Maroko & Andalusia", "Moroccan & Andalusian", "Marroquí y andaluza"),
  c("Maroko & Panggang", "Moroccan & grilled", "Marroquí y a la parrilla"),
  c("Maroko Tradisional", "Traditional Moroccan", "Marroquí tradicional"),
  c("Maroko, Kebab & Teh Arab", "Moroccan, kebab & Arabic tea", "Marroquí, kebab y té árabe"),
  c("Maroko, Paella Halal & Arab", "Moroccan, halal paella & Arabic", "Marroquí, paella halal y árabe"),
  c("Maroko, Paella Halal & Panggang", "Moroccan, halal paella & grilled", "Marroquí, paella halal y a la parrilla"),
  c("Panggang / Steak & Timur Tengah", "Grill / steak & Middle Eastern", "Parrilla / filetes y de Oriente Medio"),
  c("Panggang, Maroko & Spanyol Halal", "Grilled, Moroccan & halal Spanish", "A la parrilla, marroquí y española halal"),
  c("Persia / Iran", "Persian / Iranian", "Persa / iraní"),
  c("Tapas Spanyol & Paella", "Spanish tapas & paella", "Tapas españolas y paella"),
  c("Timur Tengah & Mediterania", "Middle Eastern & Mediterranean", "De Oriente Medio y mediterránea"),
  c("Timur Tengah, Burger & Panggang", "Middle Eastern, burgers & grilled", "De Oriente Medio, hamburguesas y a la parrilla"),
  c("Timur Tengah, Kebab & Panggang", "Middle Eastern, kebab & grilled", "De Oriente Medio, kebab y a la parrilla")
)
VALS <- list(
  en = setNames(sapply(V3, `[`, 2), sapply(V3, `[`, 1)),
  es = setNames(sapply(V3, `[`, 3), sapply(V3, `[`, 1))
)
tv <- function(x, lg) {
  x <- as.character(x)
  if (lg == "id" || length(x) == 0) return(x)
  out <- unname(VALS[[lg]][x])
  ifelse(is.na(out), x, out)
}

# Nama negara dalam bahasa Inggris (kunci = negara_id di data)
EN_NEG <- c("Total seluruh dunia" = "World total", "Jerman" = "Germany", "Belgia" = "Belgium",
            "Prancis" = "France", "Irlandia" = "Ireland", "Italia" = "Italy", "Belanda" = "Netherlands",
            "Negara Nordik" = "Nordic countries", "Portugal" = "Portugal", "Inggris" = "United Kingdom",
            "Swiss" = "Switzerland", "Rusia" = "Russia", "Eropa lainnya" = "Rest of Europe",
            "Amerika Serikat" = "United States", "Amerika lainnya" = "Rest of Americas",
            "Dunia lainnya (Asia-Afrika-Oseania)" = "Rest of world (Asia-Africa-Oceania)",
            "Turki" = "Turkey", "Arab Saudi" = "Saudi Arabia", "Uni Emirat Arab" = "United Arab Emirates",
            "Argentina" = "Argentina", "Brasil" = "Brazil", "Chile" = "Chile", "Meksiko" = "Mexico",
            "Kanada" = "Canada", "Venezuela" = "Venezuela", "Jepang" = "Japan", "Tiongkok" = "China",
            "Korea" = "South Korea", "Israel" = "Israel", "India" = "India", "Filipina" = "Philippines")

# ---------------------------------------------------------------- Data -----
# Data 1: jumlah turis asing menurut negara asal (INE Frontur 2016-2025)
dat <- read.csv("data_turis_spanyol_2016-2025_rapi.csv",
                fileEncoding = "UTF-8-BOM", na.strings = c("", "NA"),
                stringsAsFactors = FALSE)
names(dat) <- c("negara_es", "negara_id", "kategori", "induk",
                "tahun", "jumlah", "perubahan")
is_grup <- dat$kategori == "Kelompok negara"
nm_es <- ifelse(is.na(dat$negara_es) | dat$negara_es == "", dat$negara_id, dat$negara_es)
nm_en <- unname(EN_NEG[dat$negara_id])
nm_en <- ifelse(is.na(nm_en), dat$negara_id, nm_en)
dat$label_id <- ifelse(is_grup, paste0(dat$negara_id, " (gabungan)"), dat$negara_id)
dat$label_en <- ifelse(is_grup, paste0(nm_en, " (aggregate)"), nm_en)
dat$label_es <- ifelse(is_grup, paste0(nm_es, " (agregado)"), nm_es)
TAHUN <- sort(unique(dat$tahun))
TAHUN_PANDEMI <- c(2020, 2021)

# Tabel pencarian nama negara per bahasa
ENT <- dat[!duplicated(dat$negara_id), c("negara_id", "label_id", "label_en", "label_es")]
lab_of <- function(ids, lg) ENT[[paste0("label_", lg)]][match(ids, ENT$negara_id)]

# Nama negara polos (tanpa embel-embel "gabungan") menurut bahasa terpilih
nm_neg <- function(ids, lg) {
  ids <- as.character(ids)
  if (lg == "id") return(ids)
  if (lg == "en") {
    x <- unname(EN_NEG[ids])
    return(ifelse(is.na(x), ids, x))
  }
  es <- dat$negara_es[match(ids, dat$negara_id)]
  ifelse(is.na(es) | es == "", ids, es)
}

# Data 2: estimasi jumlah gerai halal di Spanyol per tahun (dikumpulkan kelompok)
tren <- read.csv("tren_restoran_halal_2016-2025.csv", sep = ";",
                 fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)

# Data 3: direktori usaha halal (restoran, hotel, katering) di 15 kota
direktori <- read.csv("direktori_halal_spanyol.csv", sep = ";",
                      fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
direktori$tingkat_harga <- factor(direktori$tingkat_harga,
                                  levels = c("Murah", "Menengah", "Mahal"))

# Data 4 (opsional): restoran halal dari OpenStreetMap, dibuat oleh ambil_data_osm.R
ADA_OSM <- file.exists("restoran_halal_osm.csv") && file.exists("ringkasan_osm_kota.csv")
osm <- NULL
osm_kota <- NULL
if (ADA_OSM) {
  osm <- read.csv("restoran_halal_osm.csv", sep = ";", fileEncoding = "UTF-8-BOM",
                  stringsAsFactors = FALSE)
  osm_kota <- read.csv("ringkasan_osm_kota.csv", sep = ";", fileEncoding = "UTF-8-BOM",
                       stringsAsFactors = FALSE)
}

# Data 5 (BARU): jurnal dan sumber literatur yang mendasari isu ini
ADA_JURNAL <- file.exists("jurnal_wisata_halal.csv")
jurnal <- NULL
N_SPANYOL <- 0
N_JUDUL_SAJA <- 0
if (ADA_JURNAL) {
  jurnal <- read.csv("jurnal_wisata_halal.csv", fileEncoding = "UTF-8-BOM",
                     stringsAsFactors = FALSE)
  names(jurnal) <- c("no", "kumpulan", "judul", "isi", "link")
  teks_jurnal <- tolower(paste(jurnal$judul, jurnal$isi))
  N_SPANYOL <- sum(grepl("spain|spanyol|espana|españa|andalus|eropa|europe", teks_jurnal))
  N_JUDUL_SAJA <- sum(grepl("diambil dari judul", jurnal$isi, fixed = TRUE))
}

# Data 6 (BARU): ide dan peluang bisnis
ADA_BIZ <- file.exists("peluang_bisnis_wisata_halal_spanyol.csv")
biz <- NULL
SKOR_POT <- c("Sedang" = 1, "Sedang-Tinggi" = 2, "Tinggi" = 3)
WARNA_POT <- c("Tinggi" = CUPID, "Sedang-Tinggi" = MELON, "Sedang" = VERANDA)
if (ADA_BIZ) {
  biz <- read.csv("peluang_bisnis_wisata_halal_spanyol.csv", fileEncoding = "UTF-8-BOM",
                  stringsAsFactors = FALSE, check.names = FALSE)
  names(biz) <- c("no", "ide", "masalah", "target", "model", "alasan",
                  "potensi", "risiko", "langkah")
  biz$potensi <- trimws(biz$potensi)
  biz$skor <- unname(SKOR_POT[biz$potensi])
  biz$skor[is.na(biz$skor)] <- 1
}


# ---- Terjemahan isi data mentah (peluang bisnis, tren gerai, jurnal, direktori)
BIZ_TR <- list(
  en = data.frame(no = 1:10,
                  ide = c("Digital app / directory of verified halal restaurants", "Third-party halal audit and verification service for restaurants", "Halal food tourism packages (food tours and cooking classes)", "Halal catering for groups, hotels and events", "Expanding halal restaurants to second and third cities (outside Madrid, Barcelona, Andalucia)", "Halal food delivery to hotels and holiday apartments", "'Muslim-friendly' consulting and training for hotels and restaurants", "Menu translation and ingredient explanation cards", "Data and market analytics platform for halal tourism", "Muslim-friendly hotels and lodging (alcohol-free, halal kitchen, qibla direction)"),
                  masalah = c("Travellers struggle to tell fully halal restaurants from those that only have a halal menu; information is scattered", "The 'halal' label is not uniform; travellers doubt restaurants' claims", "Travellers do not know where to eat while exploring tourist cities", "Groups find it hard to get scheduled halal food in large quantities", "Outside the three main regions, halal options are very scarce", "Travellers do not want to, or cannot, walk far to find a halal restaurant", "Managers do not yet understand Muslim travellers' needs (halal, alcohol-free, prayer space)", "Language barriers stop travellers from confirming ingredients (pork, alcohol, gelatine) on menus", "Businesses lack data on the number of Muslim travellers and the distribution of halal restaurants", "Muslim travellers struggle to find lodging that also offers halal food"),
                  target = c("Individual Muslim travellers and families", "Restaurants and hotels that want to attract Muslim travellers", "Tour groups, travel agencies, Muslim families", "Travel agencies, hotels, event organisers", "Food entrepreneurs and investors", "Travellers staying in hotels or rented apartments", "Hotels, restaurants and destination managers", "Travellers who do not speak Spanish", "Regional governments, destination managers, investors", "Middle Eastern travellers and large families"),
                  model = c("Premium subscription, restaurant advertising, reservation commissions", "Audit fees, annual badge fees", "Per-person package price, partnerships with restaurants", "Catering contracts per person and per event", "Food sales; franchising", "Commission per order, delivery fee", "Consulting and training fees", "Paid app or free app with ads; printed cards", "Dashboard and report subscriptions", "Room rates and meal packages"),
                  alasan = c("Of the 34 businesses in the directory, 23 are fully halal-certified and 11 are only Muslim-friendly (still serving alcohol), so travellers need a clear filter. Visits from Turkey rose about 140% and from Saudi Arabia about 98% (2019-2025)", "Certification standards are still consolidating (2025 note) and outlets grew from about 650-800 (2016) to 1,600-1,900 (2025), so the need for verification grows too", "Historic tourist centres such as Granada and Cordoba have many Moroccan-Andalusian style restaurants; 24 of the 34 businesses are in the mid price range, suitable for affordable packages", "The directory already includes certified halal catering and a halal airport lounge priced at about EUR 20-45 per person, indicating demand from the group and corporate segment", "26 of the 34 businesses in the directory are in Andalucia (11), Madrid (8) and Cataluna (7); other regions have only 1 business each. This points to a gap in destinations such as Valencia, Murcia, the Balearic Islands and the Canary Islands", "The 2020 note shows halal restaurants survived through local delivery, and the 2024 note says digital directories are spreading", "Visits from Turkey, Saudi Arabia and the UAE are rising; their combined share of total tourists rose from about 0.58% (2019) to about 1.04% (2025)", "Total tourist arrivals in 2025 were about 96.8 million, so many people face the language barrier; it is also easy to combine with the directory", "Visit data by country of origin is available but not broken down by religion, and outlet numbers are only estimate ranges, pointing to a data gap that can be filled", "The directory includes a 5-star hotel that is 100% halal-certified and alcohol-free at about EUR 180-350 per night. Visits from Saudi Arabia rose from about 95 thousand (2022) to about 202 thousand (2024), and from the UAE from about 120 thousand to about 201 thousand, so there is a segment looking for lodging and halal food together"),
                  risiko = c("Competition from existing halal apps; the cost of keeping data accurate", "Needs cooperation with official bodies such as Instituto Halal; credibility takes time", "Seasonal; depends on partnerships with restaurants", "Logistics and cold-chain costs; certification is mandatory", "Small local Muslim population in some areas; seasonal demand", "Thin margins; competition from large delivery platforms", "Small market compared with total tourists; reputation is needed", "Accuracy of ingredient translation is critical", "Needs additional legitimate and up-to-date data sources", "High capital needs; seasonal"),
                  langkah = c("Start with 3 cities (Madrid, Barcelona, Granada) with filters for certification status, price and cuisine type", "Design a two-tier label scheme (fully halal vs halal menu) and test it with 10 restaurants", "Create 1 pilot route in Granada (Albaicin) and test it through travel agencies", "Sign contracts with 2-3 travel agencies serving Middle Eastern travellers", "Research tourist flows by city, then open a small outlet or shared kitchen (cloud kitchen) in 1 city", "Start as a dedicated 'halal' channel on an existing platform or partner with 5-10 restaurants", "Build a short training module and offer it to a hotel association in one city", "Compile a list of 100 common ingredient and menu terms in 3-4 languages", "Build a pilot dashboard (tourist trend vs outlets) and offer it to one regional government", "Start with kitchen certification and a 'halal stay' package at an existing hotel"), stringsAsFactors = FALSE),
  es = data.frame(no = 1:10,
                  ide = c("Aplicación / directorio digital de restaurantes halal verificados", "Servicio de auditoría y verificación halal de terceros para restaurantes", "Paquetes de turismo gastronómico halal (rutas gastronómicas y clases de cocina)", "Catering halal para grupos, hoteles y eventos", "Expansión de restaurantes halal a una segunda y tercera ciudad (fuera de Madrid, Barcelona y Andalucia)", "Entrega de comida halal a hoteles y apartamentos turísticos", "Consultoría y formación 'apta para musulmanes' para hoteles y restaurantes", "Servicio de traducción de menús y fichas explicativas de ingredientes", "Plataforma de datos y análisis de mercado del turismo halal", "Hoteles y alojamientos aptos para musulmanes (sin alcohol, cocina halal, dirección de la quibla)"),
                  masalah = c("Los viajeros tienen dificultad para distinguir los restaurantes totalmente halal de los que solo ofrecen menú halal; la información está dispersa", "La etiqueta 'halal' no es uniforme; los viajeros dudan de lo que afirman los restaurantes", "Los viajeros no saben dónde comer mientras recorren ciudades turísticas", "A los grupos les cuesta conseguir comida halal programada y en grandes cantidades", "Fuera de las tres regiones principales, las opciones halal son muy escasas", "Los viajeros no quieren o no pueden caminar lejos para encontrar un restaurante halal", "Los gestores aún no comprenden las necesidades de los viajeros musulmanes (halal, sin alcohol, espacio de oración)", "Las barreras idiomáticas impiden a los viajeros confirmar los ingredientes (cerdo, alcohol, gelatina) de los menús", "Las empresas carecen de datos sobre el número de viajeros musulmanes y la distribución de restaurantes halal", "A los viajeros musulmanes les cuesta encontrar alojamiento que también ofrezca comida halal"),
                  target = c("Viajeros musulmanes individuales y familias", "Restaurantes y hoteles que quieren atraer a viajeros musulmanes", "Grupos turísticos, agencias de viajes, familias musulmanas", "Agencias de viajes, hoteles, organizadores de eventos", "Empresarios de la gastronomía e inversores", "Viajeros alojados en hoteles o apartamentos de alquiler", "Hoteles, restaurantes y gestores de destinos", "Viajeros que no hablan español", "Gobiernos regionales, gestores de destinos, inversores", "Viajeros de Oriente Medio y familias numerosas"),
                  model = c("Suscripción premium, publicidad de restaurantes, comisiones por reservas", "Tarifas de auditoría y cuotas anuales de distintivo", "Precio del paquete por persona, alianzas con restaurantes", "Contratos de catering por persona y por evento", "Venta de comida; franquicias", "Comisión por pedido, tarifa de entrega", "Honorarios de consultoría y formación", "Aplicación de pago o gratuita con publicidad; tarjetas impresas", "Suscripciones a paneles e informes", "Tarifas de habitación y paquetes de comidas"),
                  alasan = c("De los 34 negocios del directorio, 23 tienen certificación halal completa y 11 son solo aptos para musulmanes (aún sirven alcohol), por lo que los viajeros necesitan un filtro claro. Las visitas desde Turquía subieron cerca de un 140% y desde Arabia Saudí cerca de un 98% (2019-2025)", "Las normas de certificación aún se están consolidando (nota de 2025) y los locales pasaron de unos 650-800 (2016) a 1.600-1.900 (2025), por lo que la necesidad de verificación también crece", "Los centros turísticos históricos como Granada y Córdoba tienen muchos restaurantes de estilo marroquí-andalusí; 24 de los 34 negocios están en el rango de precio medio, ideal para paquetes asequibles", "El directorio ya incluye catering halal certificado y una sala VIP halal de aeropuerto con precios de unos 20-45 EUR por persona, lo que indica demanda en el segmento de grupos y empresas", "26 de los 34 negocios del directorio están en Andalucia (11), Madrid (8) y Cataluna (7); las demás regiones tienen solo 1 negocio cada una. Esto indica una brecha en destinos como Valencia, Murcia, Baleares y Canarias", "La nota de 2020 muestra que los restaurantes halal sobrevivieron gracias a la entrega a domicilio local, y la nota de 2024 indica que los directorios digitales se están extendiendo", "Las visitas desde Turquía, Arabia Saudí y EAU aumentan; su peso conjunto sobre el total de turistas subió de cerca del 0,58% (2019) a cerca del 1,04% (2025)", "Las llegadas totales de turistas en 2025 fueron de unos 96,8 millones, así que muchas personas se enfrentan a la barrera del idioma; además es fácil combinarla con el directorio", "Hay datos de visitas por país de origen, pero no desglosados por religión, y el número de locales es solo un rango estimado, lo que revela una brecha de datos que se puede cubrir", "El directorio incluye un hotel de 5 estrellas con certificación halal al 100% y sin alcohol, con tarifas de unos 180-350 EUR por noche. Las visitas desde Arabia Saudí subieron de unas 95 mil (2022) a unas 202 mil (2024) y desde EAU de unas 120 mil a unas 201 mil, por lo que hay un segmento que busca alojamiento y comida halal a la vez"),
                  risiko = c("Competencia de aplicaciones halal ya existentes; coste de mantener los datos precisos", "Requiere colaborar con entidades oficiales como el Instituto Halal; la credibilidad lleva tiempo", "Estacional; depende de las alianzas con restaurantes", "Costes de logística y cadena de frío; la certificación es obligatoria", "Población musulmana local reducida en algunas zonas; demanda estacional", "Márgenes reducidos; competencia de las grandes plataformas de reparto", "Mercado pequeño frente al total de turistas; se necesita reputación", "La precisión de la traducción de ingredientes es fundamental", "Requiere fuentes de datos adicionales, legítimas y actualizadas", "Requiere mucho capital; estacional"),
                  langkah = c("Empezar con 3 ciudades (Madrid, Barcelona, Granada) con filtros por estado de certificación, precio y tipo de cocina", "Diseñar un esquema de etiqueta de dos niveles (totalmente halal vs menú halal) y probarlo en 10 restaurantes", "Crear 1 ruta piloto en Granada (Albaicín) y probarla con agencias de viajes", "Firmar contratos con 2-3 agencias de viajes que atienden a viajeros de Oriente Medio", "Investigar el flujo de turistas por ciudad y luego abrir un pequeño local o cocina compartida (cloud kitchen) en 1 ciudad", "Empezar como canal exclusivo 'halal' en una plataforma existente o aliarse con 5-10 restaurantes", "Crear un módulo de formación breve y ofrecerlo a una asociación hotelera de una ciudad", "Elaborar una lista de 100 términos comunes de ingredientes y menús en 3-4 idiomas", "Crear un panel piloto (tendencia de turistas vs locales) y ofrecerlo a un gobierno regional", "Empezar con la certificación de la cocina y un paquete 'halal stay' en un hotel ya existente"), stringsAsFactors = FALSE)
)

TREN_TR <- list(
  en = data.frame(tahun = 2016:2025,
                  wilayah = c("Madrid, Barcelona, Granada", "Madrid, Barcelona, Granada, Córdoba", "Madrid, Barcelona, Andalusia, Valencia", "Madrid, Barcelona, Granada, Málaga, Seville", "Madrid, Barcelona, Granada", "Madrid, Barcelona, Granada, Marbella", "Madrid, Barcelona, Andalusia, Valencia, Murcia", "Madrid, Barcelona, Granada, Córdoba, Seville, Málaga", "All of Spain (concentrated in Madrid, Catalonia, Andalusia)", "All of Spain (Madrid, Barcelona, Andalusia, Valencia, Balearic Islands)"),
                  catatan = c("First Expo Halal Spain held - Instituto Halal expands restaurant certification standards", "Growth in Middle Eastern visitors to Andalusia drives the opening of new halal restaurants", "Turespaña begins promoting Muslim-friendly travel guides in major cities", "Pre-pandemic peak in Muslim visitors - growth in Middle Eastern and South Asian restaurants", "Sharp drop in tourism due to COVID-19 - restaurants survive through local delivery services", "Gradual recovery of the local food sector and rising demand for halal-certified meat", "International tourism rebounds - hotels and catering begin taking Instituto Halal certification", "Expansion of modern restaurants (burgers, brunch, halal tapas) beyond traditional Middle Eastern cuisine", "Muslim population reaches ~2.4 million - integration of digital halal food directories keeps widening", "Muslim population ~2.5 million - consolidation of halal certification standards for restaurants and hospitality"), stringsAsFactors = FALSE),
  es = data.frame(tahun = 2016:2025,
                  wilayah = c("Madrid, Barcelona, Granada", "Madrid, Barcelona, Granada, Córdoba", "Madrid, Barcelona, Andalucía, Valencia", "Madrid, Barcelona, Granada, Málaga, Sevilla", "Madrid, Barcelona, Granada", "Madrid, Barcelona, Granada, Marbella", "Madrid, Barcelona, Andalucía, Valencia, Murcia", "Madrid, Barcelona, Granada, Córdoba, Sevilla, Málaga", "Toda España (concentrado en Madrid, Cataluña, Andalucía)", "Toda España (Madrid, Barcelona, Andalucía, Valencia, Baleares)"),
                  catatan = c("Primera edición de Expo Halal Spain - el Instituto Halal amplía las normas de certificación de restaurantes", "El aumento de visitantes de Oriente Medio a Andalucía impulsa la apertura de nuevos restaurantes halal", "Turespaña empieza a promover guías de viaje aptas para musulmanes en las grandes ciudades", "Máximo prepandemia de visitantes musulmanes - crecimiento de restaurantes de Oriente Medio y Asia Meridional", "Fuerte caída del turismo por la COVID-19 - los restaurantes resisten gracias al reparto a domicilio local", "Recuperación gradual del sector gastronómico local y mayor demanda de carne con certificación halal", "Repunte del turismo internacional - hoteles y catering empiezan a obtener la certificación del Instituto Halal", "Expansión de restaurantes modernos (hamburguesas, brunch, tapas halal) más allá de la cocina tradicional de Oriente Medio", "La población musulmana alcanza ~2,4 millones - la integración de directorios gastronómicos halal digitales se amplía", "Población musulmana ~2,5 millones - consolidación de las normas de certificación halal de restaurantes y hostelería"), stringsAsFactors = FALSE)
)

JURNAL_TR <- list(
  en = data.frame(no = 1:41, isi = c("Survey of 307 Muslim respondents: halal-friendly attributes influence perceived value and trust in non-Islamic destinations, which then mediate visit intention.", "Study of Indonesian Muslims' intention to visit Thailand: Shariah-oriented attributes influence the perception of halal safety, Muslim trust and visit intention.", "Systematic review: public rejection of halal tourism is mainly driven by misunderstanding, not by the availability of services.", "Muslim travellers' main motivations are recreation and work; prayer facilities and halal food still need to be improved in this non-Muslim-majority destination.", "Examines the operational challenges tour operators face when running city tours for Muslim travellers in Ho Chi Minh City.", "Case study of culinary service adaptation at a hotel in Japan, which GMTI 2023 ranks sixth among the most Muslim-friendly non-Muslim countries.", "Review that builds a conceptual framework linking a destination's Islamic attributes and experiential value to revisit intention, with satisfaction as mediator.", "Bali faces the challenge of balancing its dominant Hindu cultural identity with Muslim travellers' expectations of religiously appropriate services.", "Open-access review that maps four knowledge clusters and proposes a conceptual framework positioning halal tourism as a multi-level system.", "Discusses how Indonesian millennial Muslim travellers adapt in non-Muslim countries, including obstacles caused by limited halal facilities.", "Studies domestic Muslim tourists regarding halal destination attributes and revisit intention.", "Most supermarkets in Japan do not stock halal products, but 'ethnic' grocery shops usually sell Indian food or halal curry.", "Pork and alcohol are widely used in Japanese cooking, so finding halal food feels like an adventure; also covers language barriers and practical tips.", "Concludes that halal tourism availability in Japan is inadequate, partly because of little English-language information for Muslim tourists and difficult access to halal needs.", "Highlights that Muslim consumers visiting Japan often struggle to find halal-certified food and products.", "Qualitative study of the requirements South Korea, as a Muslim-minority country, must meet to be seen as halal-friendly: halal food, prayer facilities, transport and accommodation.", "Explains how Japan and South Korea began courting Muslim travellers after their diplomatic relations with China cooled.", "Tolerance, the difficulty of finding places to pray and of finding halal dishes in some cities make Muslim travellers very selective about destinations.", "Food abroad often contains non-halal ingredients and places of worship are rarely found, so holidays abroad are 'tricky but doable' for Muslim travellers.", "Survey: 89 percent of Indonesian Muslims make halal food availability a main attraction when travelling, and the halal factor influences destination choice at home and abroad.", "Availability of halal food and drink, prayer facilities and accommodation shape travellers' perception of Bali (Hindu-majority) as a Muslim-friendly destination.", "High-quality halal food and drink and halal information at tourist sites are the attributes rated most important.", "Discusses the attributes Muslim tourists want, including halal food availability and prayer facilities.", "Highlights the role of certification in reassuring tourists and the lack of standardisation in halal certification.", "Identifies challenges such as the lack of standardised halal certification and shortages of infrastructure in newly developing halal destinations.", "Assesses halal food performance through availability, cleanliness and accreditation in non-Islamic destinations.", "Halal food availability determines Muslim tourists' destination choice, for both Muslim and non-Muslim countries.", "Halal food availability is crucial for Muslim tourists' satisfaction and destination choice.", "Most Muslim travellers agree that halal food availability attracts them to visit non-Muslim countries.", "Integrative review citing operational challenges such as inconsistent certification standards.", "Systematic review of 27 articles on the trends, opportunities and challenges of halal tourism. (Link goes to the abstract page.)", "Discusses the factors that determine Muslim tourists' interest in visiting non-Muslim countries. (Description taken from the title.)", "Analyses the effect of halal service on revisit intention in non-Muslim-majority areas. (Description taken from the title.)", "Summary of 2014-2024 studies on Muslim-friendly tourism attributes. (Description taken from the title.)", "Explores tweets about halal tourism on social media (social media text/data analysis). (Description taken from the title.)", "Improves the accuracy of halal tourism sentiment classification using a stacking ensemble method. (Description taken from the title.)", "Sentiment analysis of tourism in Garut Regency using machine learning. (Description taken from the title.)", "Development of a mobile app for Muslim travellers. (Description taken from the title.)", "Halal restaurant mobile apps. (Description taken from the title.)", "Discusses halal gastronomy and handling food product quality in the local tourism market. (Description taken from the title.)", "Case study of purchase intention for halal street food in South Korea among Malaysian Muslim tourists. (Description taken from the title.)"), stringsAsFactors = FALSE),
  es = data.frame(no = 1:41, isi = c("Encuesta a 307 encuestados musulmanes: los atributos halal influyen en la percepción de valor y la confianza en destinos no islámicos, lo que a su vez media en la intención de visita.", "Estudio sobre la intención de musulmanes indonesios de visitar Tailandia: los atributos orientados a la sharía influyen en la percepción de seguridad halal, la confianza de los musulmanes y la intención de visita.", "Revisión sistemática: el rechazo público al turismo halal se debe sobre todo a malentendidos, no a la disponibilidad de servicios.", "Las principales motivaciones de los viajeros musulmanes son el ocio y el trabajo; las instalaciones de oración y la comida halal aún deben mejorarse en este destino de mayoría no musulmana.", "Examina los desafíos operativos de los operadores turísticos al organizar tours urbanos para viajeros musulmanes en Ciudad Ho Chi Minh.", "Estudio de caso sobre la adaptación del servicio gastronómico de un hotel en Japón, que según el GMTI 2023 ocupa el sexto puesto entre los países no musulmanes más amigables con los musulmanes.", "Revisión que construye un marco conceptual que vincula los atributos islámicos del destino y el valor de la experiencia con la intención de revisita, con la satisfacción como mediadora.", "Bali afronta el reto de equilibrar su identidad cultural hindú dominante con las expectativas de los viajeros musulmanes sobre servicios acordes con su religión.", "Revisión de acceso abierto que traza cuatro grupos de conocimiento y propone un marco conceptual que sitúa el turismo halal como un sistema de varios niveles.", "Analiza la adaptación de los viajeros musulmanes milenials indonesios en países no musulmanes, incluidos los obstáculos por la limitación de instalaciones halal.", "Estudia a turistas musulmanes nacionales en relación con los atributos de los destinos halal y la intención de revisita.", "La mayoría de los supermercados de Japón no ofrece productos halal, pero las tiendas de alimentación 'étnicas' suelen vender comida india o curry halal.", "El cerdo y el alcohol se usan mucho en la cocina japonesa, por lo que encontrar comida halal parece una aventura; también trata las barreras del idioma y ofrece consejos prácticos.", "Concluye que la oferta de turismo halal en Japón es insuficiente, entre otras razones por la escasa información en inglés para turistas musulmanes y la dificultad de acceder a lo necesario para el consumo halal.", "Destaca que los consumidores musulmanes que visitan Japón suelen tener dificultades para encontrar comida y productos con certificación halal.", "Estudio cualitativo de los requisitos que Corea del Sur, como país de minoría musulmana, debe cumplir para ser considerado amigable con lo halal: comida halal, instalaciones de oración, transporte y alojamiento.", "Explica cómo Japón y Corea del Sur empezaron a atraer a viajeros musulmanes tras el enfriamiento de sus relaciones diplomáticas con China.", "La tolerancia, la dificultad de encontrar lugares para rezar y de hallar platos halal en algunas ciudades hacen que los viajeros musulmanes sean muy selectivos con los destinos.", "La comida en el extranjero suele contener ingredientes no halal y los lugares de culto son poco frecuentes, por lo que las vacaciones fuera del país son 'difíciles pero posibles' para los viajeros musulmanes.", "Encuesta: el 89 por ciento de los musulmanes indonesios considera la disponibilidad de comida halal un atractivo principal al viajar, y el factor halal influye en la elección de destino dentro y fuera del país.", "La disponibilidad de comida y bebida halal, las instalaciones de oración y el alojamiento influyen en la percepción de los turistas sobre Bali (mayoría hindú) como destino amigable con los musulmanes.", "La comida y bebida halal de calidad y la información halal en las zonas turísticas son los atributos considerados más importantes.", "Analiza los atributos que desean los turistas musulmanes, como la disponibilidad de comida halal y las instalaciones de oración.", "Destaca el papel de la certificación para dar confianza a los turistas y la falta de normalización de la certificación halal.", "Identifica retos como la falta de certificación halal normalizada y la escasez de infraestructura en destinos halal de reciente desarrollo.", "Evalúa el desempeño de la comida halal a través de su disponibilidad, limpieza y acreditación en destinos no islámicos.", "La disponibilidad de comida halal determina la elección de destino de los turistas musulmanes, tanto en países musulmanes como no musulmanes.", "La disponibilidad de comida halal es crucial para la satisfacción de los turistas musulmanes y la elección de destino.", "La mayoría de los viajeros musulmanes coincide en que la disponibilidad de comida halal los atrae a visitar países no musulmanes.", "Revisión integradora que menciona retos operativos como normas de certificación inconsistentes.", "Revisión sistemática de 27 artículos sobre las tendencias, oportunidades y desafíos del turismo halal. (El enlace lleva a la página del resumen.)", "Analiza los factores determinantes del interés de los turistas musulmanes en visitar países no musulmanes. (Descripción tomada del título.)", "Analiza el efecto del servicio halal en la intención de revisita en zonas de mayoría no musulmana. (Descripción tomada del título.)", "Resumen de estudios de 2014-2024 sobre los atributos del turismo apto para musulmanes. (Descripción tomada del título.)", "Explora los tuits sobre turismo halal en redes sociales (análisis de datos/texto de redes sociales). (Descripción tomada del título.)", "Mejora la precisión de la clasificación de sentimiento del turismo halal con un método de ensamblado por apilamiento. (Descripción tomada del título.)", "Análisis de sentimiento sobre el turismo en el distrito de Garut mediante aprendizaje automático. (Descripción tomada del título.)", "Desarrollo de una aplicación móvil para viajeros musulmanes. (Descripción tomada del título.)", "Aplicaciones móviles de restaurantes halal. (Descripción tomada del título.)", "Trata la gastronomía halal y el manejo de la calidad de los productos alimentarios en el mercado turístico local. (Descripción tomada del título.)", "Estudio de caso sobre la intención de compra de comida callejera halal en Corea del Sur por parte de turistas musulmanes malasios. (Descripción tomada del título.)"), stringsAsFactors = FALSE)
)

biz_text <- function(d, lg) {
  if (lg == "id" || is.null(d) || nrow(d) == 0) return(d)
  t <- BIZ_TR[[lg]]
  i <- match(d$no, t$no)
  for (k in c("ide", "masalah", "target", "model", "alasan", "risiko", "langkah")) {
    v <- t[[k]][i]
    d[[k]] <- ifelse(is.na(v), d[[k]], v)
  }
  d
}
tren_text <- function(col, lg) {
  asli <- if (col == "wilayah") tren$wilayah_utama else tren$catatan
  if (lg == "id") return(asli)
  v <- TREN_TR[[lg]][[col]][match(tren$tahun, TREN_TR[[lg]]$tahun)]
  ifelse(is.na(v), asli, v)
}
jurnal_isi <- function(no, isi, lg) {
  if (lg == "id") return(isi)
  v <- JURNAL_TR[[lg]]$isi[match(no, JURNAL_TR[[lg]]$no)]
  ifelse(is.na(v), isi, v)
}
harga_tx <- function(x, lg) {
  x <- as.character(x)
  if (lg == "id") return(x)
  u <- if (lg == "en") {
    c(" / orang" = " / person", " / malam" = " / night", " / akses" = " / access", "(Makan " = "(Meals ")
  } else {
    c(" / orang" = " / persona", " / malam" = " / noche", " / akses" = " / acceso", "(Makan " = "(Comidas ")
  }
  for (k in names(u)) x <- gsub(k, u[[k]], x, fixed = TRUE)
  x
}
kel_lab <- function(x, lg) {
  sub("^Kumpulan", c(id = "Kumpulan", en = "Group", es = "Grupo")[[lg]], x)
}

# Topik literatur: pencocokan kata kunci pada judul + deskripsi
TOPIK <- c(
  makanan = "makanan|food|kuliner|culinary|gastronom|restoran|restaurant|dim sum",
  ibadah = "salat|ibadah|prayer|shalat|syariah|shariah",
  sertifikasi = "sertifikasi|certif|akreditasi|terstandar|standardisasi|standardization",
  niat = "niat|intention|revisit",
  informasi = "informasi|information|bahasa|language",
  jepang_korea = "jepang|japan|korea",
  bali = "bali",
  sentimen = "sentimen|sentiment|tweet|media sosial|social media",
  aplikasi = "aplikasi|mobile app|apps"
)

# Angka konteks dari sumber luar (lihat menu Catatan data untuk sumbernya)
GMTI_RANK <- 36
GMTI_DARI <- 150
GMTI_SKOR <- 53
NEGARA_MUSLIM <- c("Turki", "Arab Saudi", "Uni Emirat Arab")

# Fungsi bantu
fmt <- function(x, d = 0, lg = "id") {
  if (lg == "en") {
    formatC(x, format = "f", digits = d, big.mark = ",", decimal.mark = ".")
  } else {
    formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
  }
}
fmt_pct <- function(x, lg = "id") paste0(ifelse(x >= 0, "+", "-"), fmt(abs(x), 2, lg), "%")
nilai <- function(id, th) {
  sum(dat$jumlah[dat$negara_id %in% id & dat$tahun == th], na.rm = TRUE)
}

kpi <- function(nilai, label, catatan = NULL, warna = "") {
  tags$div(class = paste("kpi", warna),
           tags$div(class = "v", nilai),
           tags$div(class = "l", label),
           if (!is.null(catatan)) tags$div(class = "n", catatan))
}

theme_halal <- function() {
  theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#E4E3D2"),
          plot.title = element_text(face = "bold", color = DEEP),
          axis.text = element_text(color = INK),
          legend.position = "bottom")
}

dt_opts <- function(lg) {
  bahasa <- switch(lg,
                   id = list(search = "Cari:", lengthMenu = "Tampilkan _MENU_ baris",
                             info = "_START_ sampai _END_ dari _TOTAL_ baris",
                             zeroRecords = "Tidak ada data yang cocok",
                             paginate = list(previous = "Sebelumnya", `next` = "Berikutnya")),
                   en = list(search = "Search:", lengthMenu = "Show _MENU_ rows",
                             info = "_START_ to _END_ of _TOTAL_ rows",
                             zeroRecords = "No matching records",
                             paginate = list(previous = "Previous", `next` = "Next")),
                   es = list(search = "Buscar:", lengthMenu = "Mostrar _MENU_ filas",
                             info = "_START_ a _END_ de _TOTAL_ filas",
                             zeroRecords = "No hay datos coincidentes",
                             paginate = list(previous = "Anterior", `next` = "Siguiente")))
  list(pageLength = 10, scrollX = TRUE, language = bahasa)
}

# Pilihan negara untuk filter jumlah minimal (ribu) pada slider
MAXK <- floor(max(dat$jumlah[dat$kategori %in% c("Negara", "Kelompok negara")],
                  na.rm = TRUE) / 1e3 / 100) * 100

ada_data <- tapply(!is.na(dat$jumlah), dat$negara_id, any)
reg_vals <- sort(names(ada_data)[ada_data])

# Peringkat negara asal (tanpa Total dan agregat "lainnya")
ranking <- function(th, n = 10, kats = c("Negara", "Kelompok negara"), min_k = 0) {
  d <- dat[dat$tahun == th &
             dat$kategori %in% kats &
             !is.na(dat$jumlah) &
             dat$jumlah >= min_k * 1e3, ]
  d <- d[order(-d$jumlah), ]
  head(d, n)
}
top3 <- function(th) head(ranking(th, 60, "Negara", 0), 3)

# Porsi kawasan (komponen tingkat atas, jadi tidak terhitung ganda).
# Rusia dicatat terpisah sampai 2022; sejak 2023 sudah masuk "Eropa lainnya".
REGION <- list(
  "Eropa" = c("Jerman", "Belgia", "Prancis", "Irlandia", "Italia", "Belanda",
              "Negara Nordik", "Portugal", "Inggris", "Swiss", "Rusia", "Eropa lainnya"),
  "Amerika" = c("Amerika Serikat", "Amerika lainnya"),
  "Asia, Afrika, dan Oseania" = c("Dunia lainnya (Asia-Afrika-Oseania)")
)
region_data <- do.call(rbind, lapply(names(REGION), function(r) {
  agg <- aggregate(jumlah ~ tahun, data = dat[dat$negara_id %in% REGION[[r]], ], FUN = sum)
  agg$kawasan <- r
  agg
}))
region_data$kawasan <- factor(region_data$kawasan, levels = rev(names(REGION)))
region_data$share <- ave(region_data$jumlah, region_data$tahun,
                         FUN = function(x) x / sum(x) * 100)

# Blok tahun pandemi, hanya digambar bila ada di rentang tahun yang tampil
blok_pandemi <- function(lo, hi) {
  a <- max(2019.5, lo - 0.5)
  b <- min(2021.5, hi + 0.5)
  if (a < b) {
    annotate("rect", xmin = a, xmax = b, ymin = -Inf, ymax = Inf, fill = CUPID, alpha = 0.10)
  } else {
    NULL
  }
}

grafik_kawasan <- function(lo, hi, lg) {
  d <- region_data[region_data$tahun >= lo & region_data$tahun <= hi, ]
  ggplot(d, aes(x = factor(tahun), y = share, fill = kawasan)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = ifelse(share >= 4, paste0(fmt(share, 0, lg), "%"), "")),
              position = position_stack(vjust = 0.5), color = "white", size = 3.4) +
    scale_fill_manual(values = c("Eropa" = MID, "Amerika" = CUPID,
                                 "Asia, Afrika, dan Oseania" = "#7E9697"),
                      breaks = names(REGION), labels = tv(names(REGION), lg)) +
    labs(x = NULL, y = tr("y_share", lg), fill = NULL) +
    theme_halal()
}

# Gerai halal dan turis, dibandingkan per tahun (2016 = 100)
tot_tahun <- dat[dat$negara_id == "Total seluruh dunia", c("tahun", "jumlah")]
gt <- merge(tren[, c("tahun", "gerai_tengah")], tot_tahun, by = "tahun")
gt$idx_gerai <- gt$gerai_tengah / gt$gerai_tengah[gt$tahun == min(TAHUN)] * 100
gt$idx_turis <- gt$jumlah / gt$jumlah[gt$tahun == min(TAHUN)] * 100

# Unsur masakan yang dihitung dari kolom jenis masakan/layanan
KATA_MASAKAN <- c("Maroko", "Timur Tengah", "Lebanon", "Persia", "India", "Pakistan",
                  "Malaysia", "Mediterania", "Spanyol", "Andalusia", "Paella", "Panggang")

LANGS <- c("Bahasa Indonesia" = "id", "English" = "en", "Español" = "es")

# ------------------------------------------------------------------ UI -----
# JavaScript: mode gelap, aksesibilitas, pilihan bahasa (tanpa tanda kutip ganda di dalam)
js_app <- "
(function(){
  var KEY = 'hts_prefs_v1';
  var Z = [0.9, 1, 1.12, 1.25];
  var P = {dark:false, hc:false, cb:false, fs:1, lang:'id'};
  try { var s = localStorage.getItem(KEY); if (s) { var o = JSON.parse(s); for (var k in o) { P[k] = o[k]; } } } catch(e) {}
  if (P.fs < 0 || P.fs > 3) { P.fs = 1; }
  if (['id', 'en', 'es'].indexOf(P.lang) < 0) { P.lang = 'id'; }
  function save(){ try { localStorage.setItem(KEY, JSON.stringify({dark:P.dark, hc:P.hc, cb:P.cb, fs:P.fs, lang:P.lang})); } catch(e) {} }
  function mark(){
    var els = document.querySelectorAll('.lang-opt');
    for (var i = 0; i < els.length; i++) {
      els[i].classList.toggle('on', els[i].getAttribute('data-key') === P.lang);
    }
  }
  function apply(){
    var b = document.body; if (!b) { return; }
    b.classList.toggle('dark', !!(P.dark || P.hc));
    b.classList.toggle('hc', !!P.hc);
    b.classList.toggle('cb', !!P.cb);
    for (var i = 0; i < Z.length; i++) { b.classList.toggle('fs-' + i, i === P.fs); }
    b.style.setProperty('--z', Z[P.fs]);
    mark();
  }
  function closeAll(){
    var p = document.querySelectorAll('.hpop');
    for (var i = 0; i < p.length; i++) { p[i].classList.remove('show'); }
  }
  function sendLang(l){
    if (window.Shiny && Shiny.setInputValue) { Shiny.setInputValue('lang', l, {priority: 'event'}); }
  }
  window.HTS = {
    pop: function(id, ev){
      if (ev) { ev.stopPropagation(); }
      var el = document.getElementById(id);
      var open = el.classList.contains('show');
      closeAll();
      if (!open) { el.classList.add('show'); }
    },
    theme: function(){
      if (P.dark || P.hc) { P.dark = false; P.hc = false; } else { P.dark = true; }
      save(); apply();
    },
    fs: function(d){
      if (d === 0) { P.fs = 1; } else { P.fs = Math.max(0, Math.min(3, P.fs + d)); }
      save(); apply();
    },
    hc: function(){ P.hc = !P.hc; save(); apply(); },
    cb: function(){ P.cb = !P.cb; save(); apply(); },
    reset: function(){ P.dark = false; P.hc = false; P.cb = false; P.fs = 1; save(); apply(); },
    setLang: function(code){
      P.lang = code; save();
      sendLang(code);
      mark();
      closeAll();
    }
  };
  document.addEventListener('click', function(e){
    if (!e.target.closest('.hpop') && !e.target.closest('.hbtn')) { closeAll(); }
  });
  apply();
  if (window.jQuery) {
    jQuery(document).on('shiny:connected', function(){ sendLang(P.lang); apply(); });
    jQuery(document).on('shiny:value', function(){ setTimeout(mark, 60); });
  }
})();
"

css <- "
/* ===== Variabel warna (palet asli dipertahankan) ===== */
:root{--bg:#EDECDB;--card:#FFFFFF;--ink:#2B4B4A;--deep:#2A5654;--muted:#6F8587;--line:#E4E3D2;
  --pri:#6BB1AD;--mid:#3E7E7A;--acc:#E6748E;--accd:#C0516B;--soft:#F7DCDC;--soft2:#F3F7F6;
  --sb1:#6BB1AD;--sb2:#A7BCBD;--sbtxt:#1F4745;--shadow:0 6px 22px rgba(42,86,84,.12);--z:1;}
body.dark{--bg:#111D1C;--card:#1B2D2C;--ink:#DDE9E7;--deep:#BFE6E1;--muted:#9FB6B4;--line:#2C4442;
  --soft:#3B2A31;--soft2:#223837;--sb1:#1E3B39;--sb2:#14292A;--sbtxt:#E6F2F0;--shadow:0 6px 22px rgba(0,0,0,.45);}
body.cb{--pri:#56B4E9;--mid:#0072B2;--acc:#D55E00;--accd:#B04800;}
body.hc{--bg:#000;--card:#000;--ink:#fff;--deep:#FFD400;--muted:#fff;--line:#fff;--pri:#FFD400;--mid:#000;
  --acc:#FFD400;--accd:#00E5FF;--soft:#000;--soft2:#000;--sb1:#000;--sb2:#000;--sbtxt:#fff;--shadow:none;}

body, .content-wrapper, .main-sidebar, .box, .main-header .logo {
  font-family:'Inter','Segoe UI',system-ui,sans-serif;}
a{color:var(--accd);}
body.dark a{color:#F2A3B4;}
body.hc a{color:#00E5FF;text-decoration:underline;}

/* ===== Header ===== */
.skin-blue .main-header .logo{background:var(--deep);color:#fff;font-weight:800;letter-spacing:.3px;border-bottom:0;}
body.dark .skin-blue .main-header .logo{background:#0E1A19;}
.skin-blue .main-header .logo:hover{background:var(--deep);color:#fff;}
.skin-blue .main-header .navbar{background:linear-gradient(120deg,var(--deep) 0%,var(--pri) 100%);}
body.dark .skin-blue .main-header .navbar{background:linear-gradient(120deg,#0E1A19 0%,#2A5654 100%);}
body.hc .skin-blue .main-header .navbar, body.hc .skin-blue .main-header .logo{background:#000;border-bottom:2px solid #FFD400;}
.skin-blue .main-header .navbar .sidebar-toggle{color:#fff;}
.skin-blue .main-header .navbar .sidebar-toggle:hover{background:rgba(255,255,255,.18);}
.hdr-tools{display:flex;align-items:center;gap:8px;height:50px;padding-right:14px;}
.hpop-wrap{position:relative;}
.hbtn{width:36px;height:36px;border-radius:50%;border:0;background:rgba(255,255,255,.22);color:#fff;
  font-size:15px;cursor:pointer;display:flex;align-items:center;justify-content:center;padding:0;}
.hbtn:hover{background:rgba(255,255,255,.4);}
.hbtn.sun{background:#F2B544;color:#2A5654;}
.hbtn:focus{outline:3px solid #fff;outline-offset:1px;}
.ic-sun{display:none;} body.dark .ic-sun{display:inline;} body.dark .ic-moon{display:none;}
.hpop{display:none;position:absolute;right:0;top:46px;width:270px;max-width:calc(100vw - 24px);
  background:var(--card);color:var(--ink);border-radius:18px;padding:14px;z-index:3000;
  box-shadow:0 14px 38px rgba(0,0,0,.3);border:1px solid var(--line);}
.hpop.show{display:block;}
.hpop h5{margin:0 0 10px;font-size:11px;font-weight:800;letter-spacing:1px;text-transform:uppercase;color:var(--muted);}
.hpop .opt{display:block;width:100%;text-align:left;margin:0 0 7px;padding:9px 12px;border-radius:12px;
  border:1px solid var(--line);background:var(--card);color:var(--ink);font-weight:700;font-size:13px;cursor:pointer;}
.hpop .opt:hover{background:var(--soft2);}
.hpop .opt.on, body.hc .hc-btn, body.cb .cb-btn,
body.fs-0 .fs-m, body.fs-1 .fs-n, body.fs-2 .fs-p, body.fs-3 .fs-p{background:var(--acc);border-color:var(--acc);color:#fff;}
body.hc .hpop .opt.on, body.hc .hc-btn{color:#000;}
.fs-row{display:flex;gap:7px;margin-bottom:7px;}
.fs-row .opt{margin:0;text-align:center;}

/* ===== Sidebar ===== */
.skin-blue .main-sidebar, .skin-blue .left-side{background:linear-gradient(180deg,var(--sb1) 0%,var(--sb2) 100%);
  font-size:calc(14px * var(--z));}
body.hc .skin-blue .main-sidebar{border-right:2px solid #FFD400;}
.skin-blue .sidebar-menu > li > a{color:var(--sbtxt);font-weight:700;padding:12px 16px;margin:3px 10px;
  border-radius:12px;border-left:0;}
.skin-blue .sidebar-menu > li:hover > a, .skin-blue .sidebar-menu > li.active > a{
  color:var(--deep);background:var(--bg);box-shadow:inset 4px 0 0 var(--acc);}
body.dark .skin-blue .sidebar-menu > li:hover > a, body.dark .skin-blue .sidebar-menu > li.active > a{background:var(--card);}
body.hc .skin-blue .sidebar-menu > li.active > a{background:#FFD400;color:#000;}
.side-note{color:var(--sbtxt);font-size:12px;padding:18px;line-height:1.5;opacity:.9;}

/* ===== Kartu sumber data asli (sidebar) ===== */
.src-card{background:var(--card);color:var(--ink);border-radius:16px;margin:4px 14px 18px;padding:14px;
  box-shadow:0 4px 14px rgba(0,0,0,.14);border:1px solid var(--line);}
.src-card .src-h{display:block;font-size:11px;font-weight:800;letter-spacing:.8px;text-transform:uppercase;color:var(--muted);}
.src-card .src-t{font-weight:800;font-size:14px;color:var(--deep);margin:4px 0 2px;}
.src-card .src-s{font-size:11.5px;color:var(--muted);margin:0 0 10px;line-height:1.4;}
.src-btn{display:block;margin:0 0 7px;padding:9px 12px;border-radius:10px;background:var(--mid);color:#fff !important;
  font-weight:700;font-size:12.5px;line-height:1.35;text-decoration:none !important;}
.src-btn:hover{background:var(--acc);color:#fff !important;}
.src-btn .fa, .src-btn .fas{margin-right:6px;}
body.hc .src-btn{background:#FFD400;color:#000 !important;}

/* ===== Isi ===== */
.content-wrapper, .right-side{background:var(--bg);color:var(--ink);}
.content{zoom:var(--z);}
.content h3, .content h4{color:var(--deep);}
.box{background:var(--card);color:var(--ink);border:0;border-top:0;border-radius:18px;box-shadow:var(--shadow);}
.box-header{border-radius:18px 18px 0 0;color:var(--ink);}
.box-header.with-border{border-bottom:1px solid var(--line);}
.box-header .box-title{font-weight:800;color:var(--deep);}
body.hc .box, body.hc .kpi, body.hc .opp, body.hc .biz-intro, body.hc .hero{border:2px solid #fff;}
.hero{position:relative;overflow:hidden;background:linear-gradient(120deg,var(--deep) 0%,var(--pri) 68%,var(--acc) 150%);
  color:#fff;border-radius:22px;padding:30px 34px;margin-bottom:22px;box-shadow:0 10px 30px rgba(42,86,84,.25);}
.hero::after{content:'';position:absolute;right:34px;top:22px;width:46px;height:46px;border-radius:50%;
  background:#EDECDB;opacity:.9;box-shadow:0 0 0 12px rgba(255,255,255,.12);}
body.hc .hero{background:#000;}
.hero h1{margin:0 0 10px;font-weight:800;font-size:28px;line-height:1.25;padding-right:80px;color:#fff;}
.hero p{margin:0;opacity:.95;font-size:15px;max-width:780px;color:#fff;}
.hero .tag{display:inline-block;background:rgba(255,255,255,.22);border-radius:999px;
  padding:4px 13px;font-size:12px;font-weight:600;margin-bottom:12px;}
.hero-sm{padding:22px 30px;}
.hero-sm h1{font-size:24px;margin-bottom:6px;}
.kpi-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(215px,1fr));gap:16px;margin-bottom:22px;}
.kpi{position:relative;overflow:hidden;color:#fff;border-radius:18px;padding:18px 20px;border-left:0;
  background:linear-gradient(135deg,#3E7E7A,#2A5654);box-shadow:var(--shadow);}
.kpi::after{content:'';position:absolute;right:-18px;bottom:-26px;width:96px;height:96px;border-radius:50%;background:rgba(255,255,255,.14);}
.kpi-grid .kpi:nth-child(4n+2){background:linear-gradient(135deg,#E6748E,#C0516B);}
.kpi-grid .kpi:nth-child(4n+3){background:linear-gradient(135deg,#D58A8A,#B66A6A);}
.kpi-grid .kpi:nth-child(4n+4){background:linear-gradient(135deg,#4F9A96,#3E7E7A);}
body.cb .kpi-grid .kpi:nth-child(4n+2){background:linear-gradient(135deg,#D55E00,#B04800);}
body.cb .kpi-grid .kpi:nth-child(4n+1){background:linear-gradient(135deg,#0072B2,#005580);}
body.cb .kpi-grid .kpi:nth-child(4n+4){background:linear-gradient(135deg,#56B4E9,#0072B2);}
body.hc .kpi-grid .kpi{background:#000 !important;border:2px solid #FFD400;}
.kpi .v{font-size:28px;font-weight:800;color:#fff;line-height:1.1;position:relative;}
.kpi .l{font-weight:700;color:#fff;margin-top:6px;position:relative;}
.kpi .n{font-size:12px;color:rgba(255,255,255,.88);margin-top:4px;position:relative;}
.insight-list{padding-left:18px;margin:0;}
.insight-list li{margin:9px 0;line-height:1.55;}
.note-banner{background:var(--soft);border-left:6px solid var(--acc);color:var(--ink);border-radius:12px;
  padding:12px 16px;margin-bottom:18px;font-size:14px;}
.nav-tabs{border-bottom-color:var(--line);}
.nav-tabs > li > a{color:var(--ink);}
.nav-tabs > li.active > a, .nav-tabs > li.active > a:focus, .nav-tabs > li.active > a:hover{
  color:var(--deep);font-weight:700;border-bottom:3px solid var(--acc);background:var(--card);border-top-color:transparent;
  border-left-color:transparent;border-right-color:transparent;}
.tab-content{color:var(--ink);}

/* ===== Form ===== */
label, .control-label, .help-block, .checkbox label, .radio label{color:var(--ink);}
.help-block, small{color:var(--muted);}
.form-control, .selectize-input{border-radius:12px;background:var(--card);color:var(--ink);border:1px solid var(--line);}
.selectize-input > input, .selectize-input .item{color:var(--ink) !important;}
.selectize-dropdown{background:var(--card);color:var(--ink);}
.btn-default{border-radius:12px;background:var(--pri);color:#fff;border:0;font-weight:600;}
.btn-default:hover{background:var(--acc);color:#fff;}
input[type=checkbox], input[type=radio]{accent-color:var(--acc);}
pre{background:var(--soft2);color:var(--ink);border:1px solid var(--line);border-radius:12px;}
.irs--shiny .irs-bar, .irs-bar, .irs-bar-edge{background:var(--acc) !important;border-color:var(--acc) !important;}
.irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single, .irs-from, .irs-to, .irs-single{background:var(--acc) !important;}
.irs--shiny .irs-handle{border:3px solid var(--acc);background:#fff;box-shadow:0 2px 6px rgba(42,86,84,.25);}
.irs--shiny .irs-line{background:var(--line);border-color:var(--line);}
.irs-grid-text, .irs--shiny .irs-min, .irs--shiny .irs-max{color:var(--muted);}
.irs--shiny .irs-min, .irs--shiny .irs-max{background:var(--soft2);}

/* ===== Tabel (DT) ===== */
table.dataTable thead th{background:var(--mid);color:#fff;border-bottom:0;}
table.dataTable tbody tr{background:var(--card) !important;color:var(--ink);}
table.dataTable.stripe tbody tr.odd, table.dataTable.display tbody tr.odd{background:var(--soft2) !important;}
table.dataTable.hover tbody tr:hover, table.dataTable.display tbody tr:hover{background:var(--soft) !important;}
.dataTables_wrapper, .dataTables_wrapper label, .dataTables_info, .dataTables_length, .dataTables_filter{color:var(--ink) !important;}
.dataTables_wrapper .dataTables_paginate .paginate_button{color:var(--ink) !important;}
.dataTables_wrapper .dataTables_paginate .paginate_button.current{background:var(--acc) !important;color:#fff !important;border:0;}
.dataTables_wrapper input, .dataTables_wrapper select{background:var(--card);color:var(--ink);border:1px solid var(--line);border-radius:8px;}

/* ===== Grafik dan peta pada mode gelap / buta warna ===== */
.shiny-plot-output img{border-radius:12px;}
body.cb .shiny-plot-output img{filter:saturate(1.3) contrast(1.1);}
body.dark .shiny-plot-output img{filter:invert(.88) hue-rotate(180deg);}
body.dark.cb .shiny-plot-output img{filter:invert(.88) hue-rotate(180deg) saturate(1.3) contrast(1.1);}
body.dark .leaflet-tile-pane{filter:invert(1) hue-rotate(180deg) brightness(.85) contrast(.9);}

/* ===== Menu Peluang bisnis: tampilan kartu ===== */
.biz-intro{background:var(--card);border-radius:20px;padding:18px 22px;margin-bottom:18px;box-shadow:var(--shadow);
  border-left:8px solid var(--pri);}
.biz-intro .kicker{display:block;font-size:11px;font-weight:800;letter-spacing:1px;text-transform:uppercase;color:var(--muted);}
.biz-intro h3{margin:6px 0 8px;font-weight:800;font-size:20px;color:var(--deep);}
.biz-intro p{margin:0;line-height:1.6;color:var(--ink);}
.biz-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(330px,1fr));gap:18px;margin-bottom:22px;}
.opp{background:var(--card);border-radius:20px;padding:18px 20px 16px;box-shadow:var(--shadow);border-top:7px solid var(--pri);}
.opp.pot-hi{border-top-color:var(--acc);}
.opp.pot-mh{border-top-color:#E5A9A9;}
.opp.pot-md{border-top-color:var(--pri);}
.opp .tag{display:inline-block;border-radius:999px;padding:3px 12px;font-size:11px;font-weight:800;letter-spacing:.5px;
  text-transform:uppercase;color:#1F4745;margin-bottom:10px;}
.opp .tag.pot-hi{background:#E6748E;color:#fff;}
.opp .tag.pot-mh{background:#E5A9A9;color:#4A2630;}
.opp .tag.pot-md{background:#6BB1AD;color:#173A38;}
body.cb .opp .tag.pot-hi{background:#D55E00;}
body.cb .opp .tag.pot-md{background:#56B4E9;color:#06283D;}
.opp h4{margin:0 0 12px;font-weight:800;font-size:17px;line-height:1.35;color:var(--deep);}
.opp .sec{background:var(--soft2);border-radius:12px;padding:9px 12px;margin:0 0 8px;border-left:4px solid var(--pri);}
.opp .sec .lbl{display:block;font-size:11px;font-weight:800;letter-spacing:.6px;text-transform:uppercase;color:var(--mid);}
body.dark .opp .sec .lbl{color:#8FD0CB;}
.opp .sec.s-red{border-left-color:var(--acc);} .opp .sec.s-red .lbl{color:var(--accd);}
body.dark .opp .sec.s-red .lbl{color:#F2A3B4;}
.opp .sec.s-gold{border-left-color:#C9A66B;} .opp .sec.s-gold .lbl{color:#9A7A3C;}
body.dark .opp .sec.s-gold .lbl{color:#E3C58C;}
.opp .sec p{margin:3px 0 0;font-size:13.5px;line-height:1.55;color:var(--ink);}
.opp details.more{margin-top:6px;border-top:1px dashed var(--line);padding-top:6px;}
.opp details.more summary{cursor:pointer;font-weight:700;font-size:13px;color:var(--deep);outline:none;padding:3px 0;}
.opp details.more p{margin:4px 0 6px;font-size:13.5px;line-height:1.55;color:var(--ink);}
@media (max-width:767px){.biz-grid{grid-template-columns:1fr;}.hero h1{font-size:22px;padding-right:60px;}}
"

ui <- dashboardPage(
  title = "Halal Travel Spain",
  skin = "blue",
  dashboardHeader(
    title = tags$span("Halal Travel Spain"), titleWidth = 250,
    # Alat di kanan header: bahasa, aksesibilitas layar, mode terang/gelap
    tags$li(class = "dropdown",
            tags$div(class = "hdr-tools",
                     tags$div(class = "hpop-wrap",
                              tags$button(class = "hbtn", type = "button", title = "Language",
                                          `aria-label` = "Language",
                                          onclick = "HTS.pop('pop-lang',event)", icon("globe")),
                              tags$div(id = "pop-lang", class = "hpop notranslate", uiOutput("lang_panel"))),
                     tags$div(class = "hpop-wrap",
                              tags$button(class = "hbtn", type = "button", title = "Accessibility",
                                          `aria-label` = "Accessibility",
                                          onclick = "HTS.pop('pop-a11y',event)", icon("eye")),
                              tags$div(id = "pop-a11y", class = "hpop", uiOutput("a11y_panel"))),
                     tags$button(class = "hbtn sun", id = "btn-theme", type = "button",
                                 title = "Light / Dark", `aria-label` = "Light / Dark",
                                 onclick = "HTS.theme()",
                                 tags$span(class = "ic-moon", icon("moon")),
                                 tags$span(class = "ic-sun", icon("sun")))))
  ),
  dashboardSidebar(
    width = 250,
    sidebarMenuOutput("menu"),
    uiOutput("side_note")
  ),
  dashboardBody(
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700;800&display=swap"),
      tags$style(HTML(css))
    ),
    uiOutput("page_hero"),
    tabItems(
      tabItem(tabName = "home",   uiOutput("ui_home")),
      tabItem(tabName = "lit",    uiOutput("ui_lit")),
      tabItem(tabName = "data",   uiOutput("ui_data")),
      tabItem(tabName = "desk",   uiOutput("ui_desk")),
      tabItem(tabName = "muslim", uiOutput("ui_muslim")),
      tabItem(tabName = "resto",  uiOutput("ui_resto")),
      tabItem(tabName = "biz",    uiOutput("ui_biz")),
      tabItem(tabName = "reg",    uiOutput("ui_reg")),
      tabItem(tabName = "cat",    uiOutput("ui_cat"))
    ),
    tags$script(HTML(js_app))
  )
)

# -------------------------------------------------------------- Server -----
server <- function(input, output, session) {
  
  # ---- Bahasa
  lg <- reactive({
    l <- input$lang
    if (is.null(l) || !(l %in% c("id", "en", "es"))) "id" else l
  })
  tx <- function(k) tr(k, lg())
  tf <- function(k, ...) sprintf(tx(k), ...)
  ff <- function(x, d = 0) fmt(x, d, lg())
  # Ambil nilai input saat ini supaya tidak hilang ketika bahasa diganti
  keep <- function(id, default) {
    v <- isolate(input[[id]])
    if (is.null(v)) default else v
  }
  
  # ---- Menu dan catatan samping
  output$menu <- renderMenu({
    sel <- isolate(input$tabs)
    if (is.null(sel)) sel <- "home"
    sidebarMenu(
      id = "tabs",
      menuItem(tx("m_home"), tabName = "home", icon = icon("home"), selected = identical(sel, "home")),
      menuItem(tx("m_lit"), tabName = "lit", icon = icon("book"), selected = identical(sel, "lit")),
      menuItem(tx("m_data"), tabName = "data", icon = icon("table"), selected = identical(sel, "data")),
      menuItem(tx("m_desk"), tabName = "desk", icon = icon("chart-bar"), selected = identical(sel, "desk")),
      menuItem(tx("m_muslim"), tabName = "muslim", icon = icon("moon"), selected = identical(sel, "muslim")),
      menuItem(tx("m_resto"), tabName = "resto", icon = icon("utensils"), selected = identical(sel, "resto")),
      menuItem(tx("m_biz"), tabName = "biz", icon = icon("lightbulb"), selected = identical(sel, "biz")),
      menuItem(tx("m_reg"), tabName = "reg", icon = icon("chart-line"), selected = identical(sel, "reg")),
      menuItem(tx("m_cat"), tabName = "cat", icon = icon("info-circle"), selected = identical(sel, "cat"))
    )
  })
  output$side_note <- renderUI({
    tagList(
      tags$div(class = "src-card",
               tags$span(class = "src-h", icon("database"), " ", tx("src_sub")),
               tags$div(class = "src-t", tx("src_title")),
               tags$a(class = "src-btn", target = "_blank", rel = "noopener noreferrer",
                      href = "https://www.ine.es/jaxiT3/Datos.htm?t=23984#_tabs-tabla",
                      icon("external-link-alt"), tx("src_ine")),
               tags$a(class = "src-btn", target = "_blank", rel = "noopener noreferrer",
                      href = "https://certificados.institutohalal.com/?_gl=1*2ry2m9*_gcl_au*MzU1Mjg0NDc3LjE3OTUwNTE1NDk.*_ga*NDA4ODIwOTQxLjE3OTUwNTE1NDk.*_ga_E5CFR79KJM*czE3OTUxMTA3ODkkbzIkZzEkdDE3OTUxMTEzNzkkajYwJGwwJGgw#",
                      icon("external-link-alt"), tx("src_halal"))),
      tags$div(class = "side-note", tx("side_note"))
    )
  })
  
  # ---- Judul halaman (hero) untuk semua menu selain Beranda
  output$page_hero <- renderUI({
    sel <- input$tabs
    if (is.null(sel) || identical(sel, "home")) return(NULL)
    tags$div(class = "hero hero-sm",
             tags$span(class = "tag", tx("hero_tag")),
             tags$h1(tx(paste0("m_", sel))),
             tags$p(tx(paste0("sub_", sel))))
  })
  
  # ---- Panel bahasa di header
  output$lang_panel <- renderUI({
    opt <- function(lbl, l) {
      tags$button(class = "opt lang-opt", type = "button", `data-key` = l,
                  onclick = paste0("HTS.setLang('", l, "')"), lbl)
    }
    tagList(
      tags$h5(tx("lang_t")),
      opt("Bahasa Indonesia", "id"),
      opt("English", "en"),
      opt("Español", "es")
    )
  })
  
  # ---- Panel aksesibilitas layar di header
  output$a11y_panel <- renderUI({
    tagList(
      tags$h5(tx("a11y_t")),
      tags$div(class = "fs-row",
               tags$button(class = "opt fs-m", type = "button", onclick = "HTS.fs(-1)", "A-"),
               tags$button(class = "opt fs-n", type = "button", onclick = "HTS.fs(0)", "A"),
               tags$button(class = "opt fs-p", type = "button", onclick = "HTS.fs(1)", "A+")),
      tags$button(class = "opt hc-btn", type = "button", onclick = "HTS.hc()", icon("eye"), " ", tx("a11y_hc")),
      tags$button(class = "opt cb-btn", type = "button", onclick = "HTS.cb()", HTML("&#9680;"), " ", tx("a11y_cb")),
      tags$button(class = "opt", type = "button", onclick = "HTS.reset()", HTML("&#8634;"), " ", tx("a11y_reset"))
    )
  })
  
  # ================================================================ BERANDA
  output$ui_home <- renderUI({
    tagList(
      tags$div(
        class = "hero",
        tags$span(class = "tag", tx("hero_tag")),
        tags$h1(tx("hero_title")),
        tags$p(tx("hero_desc"))
      ),
      uiOutput("home_kpi"),
      fluidRow(
        box(width = 7, title = tx("ttl_insight"), uiOutput("home_insight")),
        box(width = 5, title = tx("ttl_home_region"), plotOutput("home_region", height = 330))
      ),
      if (ADA_JURNAL) {
        fluidRow(box(width = 12, title = tx("ttl_lit_home"), uiOutput("home_lit")))
      }
    )
  })
  
  output$home_kpi <- renderUI({
    th <- max(TAHUN)
    th0 <- min(TAHUN)
    tot_th <- nilai("Total seluruh dunia", th)
    tot_0 <- nilai("Total seluruh dunia", th0)
    m_th <- nilai(NEGARA_MUSLIM, th)
    m_0 <- nilai(NEGARA_MUSLIM, th0)
    g <- tren[tren$tahun == th, ]
    g_0 <- tren$gerai_tengah[tren$tahun == th0]
    tags$div(
      class = "kpi-grid",
      kpi(paste(ff(tot_th / 1e6, 1), tx("u_juta")),
          tf("k_tur", th),
          tf("k_tur_n", ff((tot_th / tot_0 - 1) * 100, 0), th0)),
      kpi(paste0(ff(m_th / tot_th * 100, 1), "%"),
          tx("k_mus"),
          tf("k_mus_n", ff(m_th / 1e6, 2), ff(m_th / m_0, 1), th0), "pink"),
      kpi(paste(ff(g$gerai_min), "-", ff(g$gerai_max)),
          tf("k_ger", th),
          tf("k_ger_n", ff(g$gerai_tengah / g_0, 1), th0), "melon"),
      kpi(nrow(direktori), tx("k_dir"),
          tf("k_dir_n", length(unique(direktori$kota)),
             ff(mean(direktori$status_halal == "Tersertifikasi halal resmi") * 100, 0)))
    )
  })
  
  output$home_insight <- renderUI({
    th <- max(TAHUN)
    th0 <- min(TAHUN)
    tot_th <- nilai("Total seluruh dunia", th)
    tot_0 <- nilai("Total seluruh dunia", th0)
    m_th <- nilai(NEGARA_MUSLIM, th)
    m_0 <- nilai(NEGARA_MUSLIM, th0)
    d3 <- top3(th)
    t19 <- nilai("Total seluruh dunia", 2019)
    t20 <- nilai("Total seluruh dunia", 2020)
    g19 <- tren$gerai_tengah[tren$tahun == 2019]
    g20 <- tren$gerai_tengah[tren$tahun == 2020]
    g_th <- tren$gerai_tengah[tren$tahun == th]
    g_0 <- tren$gerai_tengah[tren$tahun == th0]
    n_sert <- sum(direktori$status_halal == "Tersertifikasi halal resmi")
    n_lokal <- sum(grepl("Spanyol|Andalusia|Paella|Tapas", direktori$masakan))
    tabel_kota <- sort(table(direktori$kota), decreasing = TRUE)
    tags$ul(
      class = "insight-list",
      tags$li(tf("ins1", paste(lab_of(d3$negara_id, lg()), collapse = ", "),
                 ff(sum(d3$jumlah) / tot_th * 100, 0), ff(tot_th / 1e6, 1), th)),
      tags$li(tf("ins2", ff(m_0 / 1e3, 0), th0, ff(m_th / 1e3, 0), th,
                 ff(m_th / m_0, 1), ff(tot_th / tot_0, 1), ff(m_th / tot_th * 100, 1))),
      tags$li(tf("ins3", ff(g_th / g_0, 1), th0, th, ff((tot_th / tot_0 - 1) * 100, 0))),
      tags$li(tf("ins4", ff((1 - t20 / t19) * 100, 0), ff((1 - g20 / g19) * 100, 0))),
      tags$li(tf("ins5", n_sert, nrow(direktori))),
      tags$li(tf("ins6", n_lokal, nrow(direktori), names(tabel_kota)[1], max(tabel_kota))),
      if (ADA_OSM) {
        tags$li(tf("ins7",
                   ff(sum(osm_kota$halal) / sum(osm_kota$total_restoran, na.rm = TRUE) * 100, 1),
                   ff(sum(osm_kota$total_restoran, na.rm = TRUE)), nrow(osm_kota)))
      }
    )
  })
  
  output$home_region <- renderPlot({
    grafik_kawasan(min(TAHUN), max(TAHUN), lg())
  })
  
  # ======================================================= LANDASAN LITERATUR
  lit_facts <- reactive({
    c(tx("f_89"), tx("f_food"), tx("f_hard"), tx("f_cert"), tx("f_info"))
  })
  
  output$home_lit <- renderUI({
    req(ADA_JURNAL)
    f <- lit_facts()
    tagList(
      tags$ul(class = "insight-list", lapply(f[1:3], tags$li)),
      tags$small(tx("lit_home_hint"))
    )
  })
  
  output$ui_lit <- renderUI({
    if (!ADA_JURNAL) {
      return(box(width = 12, title = tx("m_lit"), tx("lit_missing")))
    }
    grp <- sort(unique(jurnal$kumpulan))
    tagList(
      fluidRow(
        box(
          width = 12, title = tx("flt"),
          fluidRow(
            column(4, checkboxGroupInput("lit_grp", tx("lit_grp"), choices = setNames(grp, kel_lab(grp, lg())),
                                         selected = keep("lit_grp", grp), inline = TRUE)),
            column(8, sliderInput("lit_min", tx("lit_min"), min = 0, max = 100,
                                  value = keep("lit_min", 0), step = 5, post = "%",
                                  width = "100%"))
          )
        )
      ),
      uiOutput("lit_kpi"),
      fluidRow(
        box(width = 7, title = tx("lit_t_topic"),
            plotOutput("lit_topic", height = 400),
            tags$small(tx("lit_topic_note"))),
        box(width = 5, title = tx("lit_t_grp"),
            plotOutput("lit_grp_plot", height = 400))
      ),
      fluidRow(box(width = 12, title = tx("lit_t_facts"), uiOutput("lit_facts"))),
      fluidRow(
        box(width = 12, title = tx("lit_t_tbl"),
            DTOutput("lit_tbl"),
            tags$small(tx("lit_tbl_note")))
      )
    )
  })
  
  jurnal_f <- reactive({
    req(ADA_JURNAL)
    jurnal[jurnal$kumpulan %in% input$lit_grp, ]
  })
  
  output$lit_kpi <- renderUI({
    d <- jurnal_f()
    tags$div(
      class = "kpi-grid",
      kpi(nrow(d), tx("lit_k1_l"), tf("lit_k1_n", nrow(jurnal))),
      kpi(length(unique(jurnal$kumpulan)), tx("lit_k2_l"), tx("lit_k2_n"), "pink"),
      kpi("89%", tx("lit_k3_l"), tx("lit_k3_n"), "melon")
    )
  })
  
  output$lit_topic <- renderPlot({
    req(input$lit_min)
    L <- lg()
    d <- jurnal_f()
    validate(need(nrow(d) > 0, tr("no_match", L)))
    txt <- tolower(paste(d$judul, d$isi))
    n <- sapply(TOPIK, function(p) sum(grepl(p, txt)))
    t <- data.frame(key = names(n), n = as.integer(n), stringsAsFactors = FALSE)
    t$persen <- t$n / nrow(d) * 100
    t <- t[t$n > 0 & t$persen >= input$lit_min, ]
    validate(need(nrow(t) > 0, tr("no_match", L)))
    t$lab <- sapply(t$key, function(k) tr(paste0("top_", k), L))
    t$lab <- factor(t$lab, levels = t$lab[order(t$persen)])
    t$tinggi <- ifelse(t$persen >= 50, "tinggi", "lain")
    ggplot(t, aes(x = lab, y = persen, fill = tinggi)) +
      geom_col(width = 0.7, show.legend = FALSE) +
      geom_text(aes(label = paste0(fmt(persen, 0, L), "% (", n, ")")), hjust = -0.1, size = 3.8) +
      scale_fill_manual(values = c(tinggi = CUPID, lain = VERANDA)) +
      scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.25)),
                         labels = function(x) paste0(x, "%")) +
      coord_flip() +
      labs(x = NULL, y = tr("lit_min", L)) +
      theme_halal()
  })
  
  output$lit_grp_plot <- renderPlot({
    L <- lg()
    g <- as.data.frame(table(jurnal$kumpulan), stringsAsFactors = FALSE)
    names(g) <- c("kumpulan", "n")
    g$kumpulan <- kel_lab(g$kumpulan, L)
    ggplot(g, aes(x = kumpulan, y = n, fill = kumpulan)) +
      geom_col(width = 0.65, show.legend = FALSE) +
      geom_text(aes(label = n), vjust = -0.5, size = 4.2) +
      scale_fill_manual(values = c(VERANDA, CUPID, MELON, SKY)[seq_len(nrow(g))]) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = tr("lit_t_grp", L)) +
      theme_halal()
  })
  
  output$lit_facts <- renderUI({
    req(ADA_JURNAL)
    tags$ul(class = "insight-list", lapply(lit_facts(), tags$li))
  })
  
  output$lit_tbl <- renderDT({
    d <- jurnal_f()
    tautan <- ifelse(is.na(d$link) | d$link == "", "",
                     paste0("<a href='", d$link, "' target='_blank' rel='noopener'>", tx("lit_open"), "</a>"))
    out <- data.frame(d$no, kel_lab(d$kumpulan, lg()),
                      htmltools::htmlEscape(d$judul),
                      htmltools::htmlEscape(jurnal_isi(d$no, d$isi, lg())), tautan,
                      stringsAsFactors = FALSE)
    names(out) <- c(tx("lit_c_no"), tx("lit_c_grp"), tx("lit_c_title"), tx("lit_c_body"), tx("lit_c_link"))
    datatable(out, rownames = FALSE, escape = FALSE, options = dt_opts(lg()))
  })
  
  # ================================================================ LIHAT DATA
  output$ui_data <- renderUI({
    cats <- sort(unique(dat$kategori))
    fluidRow(
      box(
        width = 12, title = tx("data_title"),
        tabsetPanel(
          id = "data_tabs", selected = keep("data_tabs", "ine"),
          tabPanel(
            tx("dt_ine"), value = "ine", br(),
            fluidRow(
              column(4, checkboxGroupInput("f_tahun", tx("f_year_cb"), choices = TAHUN,
                                           selected = keep("f_tahun", TAHUN), inline = TRUE)),
              column(4, selectInput("f_kat", tx("f_cat1"),
                                    choices = c(setNames("Semua", tx("all")), setNames(cats, tv(cats, lg()))),
                                    selected = keep("f_kat", "Semua"))),
              column(4, br(), downloadButton("dl", tx("dl")))
            ),
            DTOutput("tbl")
          ),
          tabPanel(tx("dt_tren"), value = "tren", br(), DTOutput("tbl_tren")),
          tabPanel(tx("dt_dir"), value = "dir", br(), DTOutput("tbl_direktori"),
                   tags$small(tx("d_note")))
        )
      )
    )
  })
  
  tbl_data <- reactive({
    req(input$f_kat)
    d <- dat[dat$tahun %in% as.integer(input$f_tahun), ]
    if (input$f_kat != "Semua") d <- d[d$kategori == input$f_kat, ]
    out <- d[, c("negara_es", "negara_id", "kategori", "induk", "tahun", "jumlah", "perubahan")]
    out$kategori <- tv(out$kategori, lg())
    out$negara_id <- nm_neg(out$negara_id, lg())
    out$induk <- nm_neg(out$induk, lg())
    names(out) <- c(tx("c_es"), tx("c_id"), tx("c_kat"), tx("c_induk"), tx("c_tahun"),
                    tx("c_jumlah"), tx("c_perub"))
    out
  })
  
  output$tbl <- renderDT({
    d <- tbl_data()
    mark <- if (lg() == "en") "," else "."
    dm <- if (lg() == "en") "." else ","
    datatable(d, rownames = FALSE, options = dt_opts(lg())) %>%
      formatRound(names(d)[6], digits = 0, mark = mark, dec.mark = dm)
  })
  
  output$dl <- downloadHandler(
    filename = function() "data_turis_spanyol_terfilter.csv",
    content = function(file) {
      write.csv(tbl_data(), file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  output$tbl_tren <- renderDT({
    d <- tren[, c("tahun", "gerai_min", "gerai_max", "tumbuh_min", "tumbuh_max",
                  "wilayah_utama", "catatan")]
    d$wilayah_utama <- tren_text("wilayah", lg())
    d$catatan <- tren_text("catatan", lg())
    names(d) <- c(tx("c_tahun"), tx("t_gmin"), tx("t_gmax"), tx("t_pmin"), tx("t_pmax"),
                  tx("t_wil"), tx("t_cat"))
    datatable(d, rownames = FALSE, options = dt_opts(lg()))
  })
  
  output$tbl_direktori <- renderDT({
    d <- direktori[, c("kota", "nama", "jenis_usaha", "status_halal", "alkohol",
                       "masakan", "tingkat_harga", "harga_estimasi", "alamat")]
    d$status_halal <- tv(d$status_halal, lg())
    d$alkohol <- tv(d$alkohol, lg())
    d$tingkat_harga <- tv(d$tingkat_harga, lg())
    d$jenis_usaha <- tv(d$jenis_usaha, lg())
    d$masakan <- tv(d$masakan, lg())
    d$harga_estimasi <- harga_tx(d$harga_estimasi, lg())
    names(d) <- c(tx("d_kota"), tx("d_nama"), tx("d_jenis"), tx("d_status"), tx("d_alk"),
                  tx("d_masakan"), tx("d_tingkat"), tx("d_harga"), tx("d_alamat"))
    datatable(d, rownames = FALSE, options = dt_opts(lg()))
  })
  
  # ======================================================= DESKRIPTIF DAN PLOT
  output$ui_desk <- renderUI({
    cats <- c("Negara", "Kelompok negara")
    tagList(
      fluidRow(
        box(
          width = 12, title = tx("flt"),
          fluidRow(
            column(3, sliderInput("tahun", tx("f_year"), min = min(TAHUN), max = max(TAHUN),
                                  value = keep("tahun", max(TAHUN)), step = 1, sep = "",
                                  animate = animationOptions(interval = 1500))),
            column(3, sliderInput("topn", tx("f_topn"), min = 3, max = 15,
                                  value = keep("topn", 10), step = 1)),
            column(3, sliderInput("minjt", tx("f_mink"), min = 0, max = MAXK,
                                  value = keep("minjt", 0), step = 50)),
            column(3, sliderInput("rng", tx("f_rng"), min = min(TAHUN), max = max(TAHUN),
                                  value = keep("rng", range(TAHUN)), step = 1, sep = ""))
          ),
          checkboxGroupInput("kat_rank", tx("f_catrank"),
                             choices = setNames(cats, tv(cats, lg())),
                             selected = keep("kat_rank", cats), inline = TRUE)
        )
      ),
      uiOutput("d_kpi"),
      fluidRow(
        box(width = 12, title = tx("ttl_rank"), plotOutput("p_rank", height = 400))
      ),
      fluidRow(
        box(width = 6, title = tx("ttl_trend"),
            selectInput("ent", tx("ent"),
                        choices = setNames(ENT$negara_id, lab_of(ENT$negara_id, lg())),
                        selected = keep("ent", "Total seluruh dunia")),
            plotOutput("p_trend", height = 300),
            tags$small(tx("trend_note"))),
        box(width = 6, title = tx("ttl_region"), plotOutput("p_region", height = 400))
      ),
      fluidRow(
        box(width = 12, title = tx("ttl_desc"), DTOutput("t_desc"), tags$small(tx("desc_note")))
      )
    )
  })
  
  output$d_kpi <- renderUI({
    req(input$tahun)
    th <- as.integer(input$tahun)
    t <- dat[dat$negara_id == "Total seluruh dunia" & dat$tahun == th, ]
    d3 <- top3(th)
    share <- sum(d3$jumlah) / t$jumlah * 100
    tags$div(
      class = "kpi-grid",
      kpi(paste(ff(t$jumlah / 1e6, 1), tx("u_juta")), tf("k_tur", th), tx("d_k1_n")),
      kpi(if (is.na(t$perubahan)) "-" else fmt_pct(t$perubahan, lg()),
          tf("d_k2_l", th - 1), tx("d_k2_n"),
          if (!is.na(t$perubahan) && t$perubahan < 0) "melon" else ""),
      kpi(paste0(ff(share, 0), "%"), tx("d_k3_l"),
          paste(lab_of(d3$negara_id, lg()), collapse = ", "), "pink")
    )
  })
  
  output$p_rank <- renderPlot({
    req(input$tahun, input$topn, input$minjt)
    L <- lg()
    d <- ranking(as.integer(input$tahun), input$topn, input$kat_rank, input$minjt)
    validate(need(nrow(d) > 0, tr("no_match", L)))
    d$lab <- lab_of(d$negara_id, L)
    d$lab <- factor(d$lab, levels = rev(d$lab))
    d$grup <- ifelse(seq_len(nrow(d)) <= 3, "top", "lain")
    ggplot(d, aes(x = lab, y = jumlah / 1e6, fill = grup)) +
      geom_col(width = 0.7, show.legend = FALSE) +
      geom_text(aes(label = paste0(fmt(jumlah / 1e6, 2, L), " ", tr("u_short", L))),
                hjust = -0.1, size = 4) +
      scale_fill_manual(values = c(top = CUPID, lain = VERANDA)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
      coord_flip() +
      labs(x = NULL, y = tr("y_mil", L)) +
      theme_halal()
  })
  
  output$p_trend <- renderPlot({
    req(input$ent, input$rng, input$tahun)
    L <- lg()
    rng <- input$rng
    d <- dat[dat$negara_id == input$ent & dat$tahun >= rng[1] & dat$tahun <= rng[2], ]
    validate(need(any(!is.na(d$jumlah)), tr("no_num", L)))
    sel <- d[d$tahun == as.integer(input$tahun) & !is.na(d$jumlah), ]
    ggplot(d, aes(x = tahun, y = jumlah / 1e6)) +
      blok_pandemi(rng[1], rng[2]) +
      geom_line(color = MID, linewidth = 1.1) +
      geom_point(color = MID, size = 2.5) +
      geom_point(data = sel, color = CUPID, size = 5) +
      geom_text(data = sel, aes(label = paste0(fmt(jumlah / 1e6, 2, L), " ", tr("u_short", L))),
                vjust = -1.3, size = 4.2) +
      scale_x_continuous(breaks = TAHUN[TAHUN >= rng[1] & TAHUN <= rng[2]]) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
      labs(x = NULL, y = tr("y_mil", L), title = lab_of(input$ent, L)) +
      theme_halal()
  })
  
  output$p_region <- renderPlot({
    req(input$rng)
    grafik_kawasan(input$rng[1], input$rng[2], lg())
  })
  
  output$t_desc <- renderDT({
    req(input$tahun, input$minjt)
    L <- lg()
    d <- dat[dat$tahun == as.integer(input$tahun) & dat$kategori == "Negara" &
               !is.na(dat$jumlah) & dat$jumlah >= input$minjt * 1e3, ]
    validate(need(nrow(d) >= 2, tr("no_match", L)))
    x <- d$jumlah
    tab <- data.frame(
      Ukuran = c(tx("s_n"), tx("s_mean"), tx("s_median"), tx("s_sd"), tx("s_min"), tx("s_max")),
      Nilai = c(as.character(length(x)), ff(mean(x)), ff(median(x)), ff(sd(x)),
                ff(min(x)), ff(max(x))),
      Keterangan = c("", "", "", "", lab_of(d$negara_id[which.min(x)], L),
                     lab_of(d$negara_id[which.max(x)], L)),
      stringsAsFactors = FALSE
    )
    names(tab) <- c(tx("s_measure"), tx("s_value"), tx("s_note"))
    datatable(tab, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })
  
  # ========================================================= WISATAWAN MUSLIM
  output$ui_muslim <- renderUI({
    tagList(
      uiOutput("m_kpi"),
      fluidRow(
        box(width = 7, title = tx("ttl_mneg"), plotOutput("m_negara", height = 340)),
        box(width = 5, title = tx("ttl_mdun"), plotOutput("m_dunia", height = 340))
      ),
      fluidRow(
        box(width = 12, title = tx("ttl_read"), tags$p(tx("read1")), tags$p(tx("read2")))
      )
    )
  })
  
  output$m_kpi <- renderUI({
    tags$div(
      class = "kpi-grid",
      kpi(paste0("#", GMTI_RANK, " ", tx("of"), " ", GMTI_DARI), tx("mk1_l"),
          tf("mk1_n", GMTI_SKOR), "pink"),
      kpi(tx("mk2_v"), tx("mk2_l"), tx("mk2_n")),
      kpi(tx("mk3_v"), tx("mk3_l"), tx("mk3_n"), "melon")
    )
  })
  
  output$m_negara <- renderPlot({
    L <- lg()
    d <- dat[dat$negara_id %in% NEGARA_MUSLIM & !is.na(dat$jumlah), ]
    ggplot(d, aes(x = tahun, y = jumlah / 1e3, color = negara_id)) +
      blok_pandemi(min(TAHUN), max(TAHUN)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.8) +
      scale_color_manual(values = c("Turki" = MID, "Arab Saudi" = CUPID, "Uni Emirat Arab" = "#C9A66B"),
                         breaks = NEGARA_MUSLIM, labels = lab_of(NEGARA_MUSLIM, L)) +
      scale_x_continuous(breaks = TAHUN) +
      scale_y_continuous(labels = function(x) fmt(x, 0, L)) +
      labs(x = NULL, y = tr("y_ribu", L), color = NULL) +
      theme_halal()
  })
  
  output$m_dunia <- renderPlot({
    L <- lg()
    lv <- c(tr("p2024", L), tr("p2025", L), tr("p2030", L))
    d <- data.frame(periode = factor(lv, levels = lv), juta = c(176, 196, 245))
    ggplot(d, aes(x = periode, y = juta, fill = periode)) +
      geom_col(width = 0.6, show.legend = FALSE) +
      geom_text(aes(label = juta), vjust = -0.5, size = 4.2) +
      scale_fill_manual(values = c(MID, CUPID, SKY)) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = tr("y_arr", L)) +
      theme_halal()
  })
  
  # ============================================================ RESTORAN HALAL
  output$ui_resto <- renderUI({
    kota_dir <- sort(unique(direktori$kota))
    kota_osm <- if (ADA_OSM) sort(osm_kota$kota) else character(0)
    tabsetPanel(
      id = "resto_tabs", selected = keep("resto_tabs", "nasional"),
      tabPanel(
        tx("r_tab1"), value = "nasional", br(),
        uiOutput("t_kpi"),
        fluidRow(
          box(width = 7, title = tx("ttl_gerai"), plotOutput("t_gerai", height = 340)),
          box(width = 5, title = tx("ttl_idx"), plotOutput("t_indeks", height = 340))
        ),
        fluidRow(box(width = 12, title = tx("ttl_yr"), DTOutput("t_tbl")))
      ),
      tabPanel(
        tx("r_tab2"), value = "direktori", br(),
        fluidRow(
          box(
            width = 12, title = tx("flt"),
            fluidRow(
              column(4, selectInput("r_kota", tx("r_city"),
                                    choices = setNames(c("Semua", kota_dir), c(tx("all"), kota_dir)),
                                    selected = keep("r_kota", "Semua"))),
              column(4, br(), checkboxInput("r_cert", tx("r_cert"), keep("r_cert", FALSE)))
            )
          )
        ),
        uiOutput("r_kpi"),
        fluidRow(
          box(width = 7, title = tx("ttl_map"),
              leafletOutput("r_map", height = 390),
              tags$small(tx("map_note"))),
          box(width = 5, title = tx("ttl_kota"), plotOutput("r_kota_plot", height = 420))
        ),
        fluidRow(
          box(width = 4, title = tx("ttl_status"), plotOutput("r_status", height = 300)),
          box(width = 4, title = tx("ttl_harga"), plotOutput("r_harga", height = 300)),
          box(width = 4, title = tx("ttl_mas"), plotOutput("r_masakan", height = 300))
        ),
        fluidRow(box(width = 12, title = tx("ttl_list"), DTOutput("r_tbl")))
      ),
      tabPanel(
        tx("r_tab3"), value = "osm", br(),
        fluidRow(
          box(
            width = 12, title = tx("flt"),
            fluidRow(
              column(4, selectInput("o_kota", tx("r_city"),
                                    choices = setNames(c("Semua", kota_osm), c(tx("all"), kota_osm)),
                                    selected = keep("o_kota", "Semua"))),
              column(8, br(), tags$small(tx("o_note")))
            )
          )
        ),
        uiOutput("o_kpi"),
        fluidRow(
          box(width = 8, title = tx("ttl_omap"),
              leafletOutput("o_map", height = 480),
              tags$small(tx("omap_note"))),
          box(width = 4, title = tx("ttl_oporsi"), plotOutput("o_porsi", height = 480))
        ),
        fluidRow(box(width = 12, title = tx("ttl_otbl"), DTOutput("o_tbl")))
      )
    )
  })
  
  # ---- tren nasional
  output$t_kpi <- renderUI({
    th <- max(TAHUN)
    th0 <- min(TAHUN)
    g <- tren[tren$tahun == th, ]
    g_0 <- tren[tren$tahun == th0, ]
    tags$div(
      class = "kpi-grid",
      kpi(paste(ff(g$gerai_min), "-", ff(g$gerai_max)), tf("t1_l", th),
          tf("t1_n", ff(g_0$gerai_min), ff(g_0$gerai_max), th0)),
      kpi(tf("t2_v", ff(g$gerai_tengah / g_0$gerai_tengah, 1)), tx("t2_l"),
          tf("t2_n", th0, th), "pink"),
      kpi(paste0(ff(g$tumbuh_min, 0), "% - ", ff(g$tumbuh_max, 0), "%"),
          tf("t3_l", th), tx("t3_n"), "melon")
    )
  })
  
  output$t_gerai <- renderPlot({
    L <- lg()
    ggplot(tren, aes(x = tahun)) +
      blok_pandemi(min(TAHUN), max(TAHUN)) +
      geom_ribbon(aes(ymin = gerai_min, ymax = gerai_max), fill = VERANDA, alpha = 0.3) +
      geom_line(aes(y = gerai_tengah), color = MID, linewidth = 1.2) +
      geom_point(aes(y = gerai_tengah), color = CUPID, size = 3.2) +
      scale_x_continuous(breaks = TAHUN) +
      scale_y_continuous(labels = function(x) fmt(x, 0, L)) +
      labs(x = NULL, y = tr("y_gerai", L), caption = tr("cap_gerai", L)) +
      theme_halal()
  })
  
  output$t_indeks <- renderPlot({
    L <- lg()
    s1 <- tr("s_gerai", L)
    s2 <- tr("s_turis", L)
    idx <- rbind(
      data.frame(tahun = gt$tahun, seri = s1, nilai = gt$idx_gerai, stringsAsFactors = FALSE),
      data.frame(tahun = gt$tahun, seri = s2, nilai = gt$idx_turis, stringsAsFactors = FALSE)
    )
    ggplot(idx, aes(x = tahun, y = nilai, color = seri)) +
      geom_hline(yintercept = 100, color = SKY, linetype = "dashed") +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.6) +
      scale_color_manual(values = setNames(c(CUPID, MID), c(s1, s2))) +
      scale_x_continuous(breaks = c(2016, 2018, 2020, 2022, 2024)) +
      labs(x = NULL, y = tr("y_idx", L), color = NULL) +
      theme_halal()
  })
  
  output$t_tbl <- renderDT({
    d <- data.frame(
      tren$tahun,
      paste(ff(tren$gerai_min), "-", ff(tren$gerai_max)),
      paste0(ff(tren$tumbuh_min, 0), "% ", tx("yr_to"), " ", ff(tren$tumbuh_max, 0), "%"),
      tren_text("wilayah", lg()),
      tren_text("catatan", lg()),
      stringsAsFactors = FALSE
    )
    names(d) <- c(tx("c_tahun"), tx("yr_est"), tx("yr_gr"), tx("yr_wil"), tx("yr_cat"))
    datatable(d, rownames = FALSE, options = dt_opts(lg()))
  })
  
  # ---- direktori
  dir_f <- reactive({
    req(input$r_kota)
    d <- direktori
    if (input$r_kota != "Semua") d <- d[d$kota == input$r_kota, ]
    if (isTRUE(input$r_cert)) d <- d[d$status_halal == "Tersertifikasi halal resmi", ]
    d
  })
  
  output$r_kpi <- renderUI({
    d <- dir_f()
    validate(need(nrow(d) > 0, tx("no_biz")))
    harga_top <- names(sort(table(d$tingkat_harga), decreasing = TRUE))[1]
    n_cert <- sum(d$status_halal == "Tersertifikasi halal resmi")
    tags$div(
      class = "kpi-grid",
      kpi(nrow(d), tx("rk1_l"), tf("rk1_n", length(unique(d$kota)))),
      kpi(paste0(ff(mean(d$status_halal == "Tersertifikasi halal resmi") * 100, 0), "%"),
          tx("rk2_l"), tf("rk2_n", n_cert), "pink"),
      kpi(paste0(ff(mean(d$alkohol == "Menyediakan alkohol") * 100, 0), "%"),
          tx("rk3_l"), tx("rk3_n"), "melon"),
      kpi(tv(harga_top, lg()), tx("rk4_l"), tx("rk4_n"))
    )
  })
  
  output$r_map <- renderLeaflet({
    d <- dir_f()
    validate(need(nrow(d) > 0, tx("no_biz")))
    agg <- aggregate(nama ~ kota + lat + lon, data = d, FUN = length)
    names(agg)[4] <- "n"
    daftar <- tapply(d$nama, d$kota, function(x) paste(x, collapse = "<br>"))
    agg$daftar <- as.character(daftar[agg$kota])
    agg$lbl <- paste0(agg$kota, ": ", agg$n, " ", tx("r_biz"))
    agg$pop <- paste0("<b>", agg$kota, "</b><br>", agg$daftar)
    daratan <- agg[agg$lat > 35, ]
    if (nrow(daratan) == 0) daratan <- agg
    leaflet(agg) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~lon, lat = ~lat, radius = ~(8 + 3 * n),
        color = DEEP, weight = 2, fillColor = CUPID, fillOpacity = 0.85,
        label = ~lbl, popup = ~pop
      ) %>%
      fitBounds(lng1 = min(daratan$lon) - 1, lat1 = min(daratan$lat) - 1,
                lng2 = max(daratan$lon) + 1, lat2 = max(daratan$lat) + 1)
  })
  
  output$r_kota_plot <- renderPlot({
    L <- lg()
    d <- dir_f()
    validate(need(nrow(d) > 0, tr("no_biz", L)))
    cnt <- aggregate(nama ~ kota + wilayah, data = d, FUN = length)
    names(cnt)[3] <- "n"
    ggplot(cnt, aes(x = reorder(kota, n), y = n, fill = wilayah)) +
      geom_col(width = 0.7) +
      geom_text(aes(label = n), hjust = -0.3, size = 4.2) +
      scale_fill_manual(values = WARNA_WILAYAH) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      coord_flip() +
      labs(x = NULL, y = tr("y_biz", L), fill = NULL) +
      guides(fill = guide_legend(nrow = 3)) +
      theme_halal()
  })
  
  output$r_status <- renderPlot({
    L <- lg()
    d <- dir_f()
    validate(need(nrow(d) > 0, tr("no_biz", L)))
    st <- as.data.frame(table(d$status_halal), stringsAsFactors = FALSE)
    names(st) <- c("status", "n")
    st$status_t <- tv(st$status, L)
    kunci <- c("Tersertifikasi halal resmi", "Ramah Muslim (menu halal)")
    ggplot(st, aes(x = status_t, y = n, fill = status_t)) +
      geom_col(width = 0.6, show.legend = FALSE) +
      geom_text(aes(label = n), hjust = -0.4, size = 4.2) +
      scale_fill_manual(values = setNames(c(MID, CUPID), tv(kunci, L))) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
      coord_flip() +
      labs(x = NULL, y = tr("y_n", L)) +
      theme_halal()
  })
  
  output$r_harga <- renderPlot({
    L <- lg()
    d <- dir_f()
    validate(need(nrow(d) > 0, tr("no_biz", L)))
    lv <- levels(direktori$tingkat_harga)
    tb <- table(factor(d$tingkat_harga, levels = lv))
    h <- data.frame(tingkat = factor(tv(names(tb), L), levels = tv(lv, L)),
                    n = as.integer(tb), stringsAsFactors = FALSE)
    ggplot(h, aes(x = tingkat, y = n)) +
      geom_col(width = 0.65, fill = VERANDA) +
      geom_text(aes(label = n), vjust = -0.5, size = 4.2) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = tr("y_n", L), caption = tr("cap_harga", L)) +
      theme_halal()
  })
  
  output$r_masakan <- renderPlot({
    L <- lg()
    d <- dir_f()
    validate(need(nrow(d) > 0, tr("no_biz", L)))
    n <- sapply(KATA_MASAKAN, function(k) sum(grepl(k, d$masakan, fixed = TRUE)))
    m <- data.frame(masakan = names(n), jumlah = as.integer(n), stringsAsFactors = FALSE)
    m <- m[m$jumlah > 0, ]
    validate(need(nrow(m) > 0, tr("no_cuisine", L)))
    m$lab <- tv(m$masakan, L)
    m$lab <- factor(m$lab, levels = m$lab[order(m$jumlah)])
    ggplot(m, aes(x = lab, y = jumlah)) +
      geom_col(width = 0.7, fill = MELON) +
      geom_text(aes(label = jumlah), hjust = -0.3, size = 4) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      coord_flip() +
      labs(x = NULL, y = tr("y_mas", L)) +
      theme_halal()
  })
  
  output$r_tbl <- renderDT({
    d <- dir_f()
    d <- d[, c("kota", "nama", "jenis_usaha", "status_halal", "masakan",
               "tingkat_harga", "harga_estimasi", "alamat")]
    d$status_halal <- tv(d$status_halal, lg())
    d$tingkat_harga <- tv(d$tingkat_harga, lg())
    d$jenis_usaha <- tv(d$jenis_usaha, lg())
    d$masakan <- tv(d$masakan, lg())
    d$harga_estimasi <- harga_tx(d$harga_estimasi, lg())
    names(d) <- c(tx("d_kota"), tx("d_nama"), tx("d_jenis"), tx("d_status"), tx("d_masakan"),
                  tx("d_tingkat"), tx("d_harga"), tx("d_alamat"))
    datatable(d, rownames = FALSE, options = dt_opts(lg()))
  })
  
  # ---- peta OpenStreetMap
  osm_f <- reactive({
    validate(need(ADA_OSM, tx("no_osm_file")))
    req(input$o_kota)
    d <- osm
    if (input$o_kota != "Semua") d <- d[d$kota == input$o_kota, ]
    d
  })
  
  output$o_kpi <- renderUI({
    d <- osm_f()
    validate(need(nrow(d) > 0, tx("no_osm")))
    rk <- if (input$o_kota == "Semua") osm_kota else osm_kota[osm_kota$kota == input$o_kota, ]
    total <- sum(rk$total_restoran, na.rm = TRUE)
    porsi <- if (is.na(total) || total == 0) "-" else paste0(ff(nrow(d) / total * 100, 1), "%")
    tags$div(
      class = "kpi-grid",
      kpi(ff(nrow(d)), tx("ok1_l"), tf("rk1_n", length(unique(d$kota)))),
      kpi(porsi, tx("ok2_l"), tf("ok2_n", ff(total)), "pink"),
      kpi(ff(sum(d$tanda_halal == "Hanya halal")), tx("ok3_l"), tx("ok3_n"), "melon")
    )
  })
  
  output$o_map <- renderLeaflet({
    L <- lg()
    d <- osm_f()
    validate(need(nrow(d) > 0, tr("no_osm", L)))
    kunci <- c("Hanya halal", "Menyediakan halal", "Masakan halal (cuisine)")
    d$tanda_t <- tv(d$tanda_halal, L)
    pal <- colorFactor(c(CUPID, MID, MELON), domain = tv(kunci, L))
    nama <- ifelse(is.na(d$nama) | d$nama == "", tr("o_unnamed", L), d$nama)
    masakan <- ifelse(is.na(d$masakan) | d$masakan == "", "",
                      paste0("<br>", tr("o_cuisine", L), ": ", d$masakan))
    d$popup <- paste0("<b>", nama, "</b><br>", d$jenis, masakan, "<br>", d$tanda_t)
    leaflet(d) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~lon, lat = ~lat, radius = 7, stroke = TRUE, weight = 1, color = "#FFFFFF",
        fillColor = ~pal(tanda_t), fillOpacity = 0.9, popup = ~popup,
        clusterOptions = markerClusterOptions()
      ) %>%
      addLegend("bottomright", pal = pal, values = ~tanda_t,
                title = tr("o_legend", L), opacity = 1) %>%
      fitBounds(lng1 = min(d$lon) - 0.01, lat1 = min(d$lat) - 0.01,
                lng2 = max(d$lon) + 0.01, lat2 = max(d$lat) + 0.01)
  })
  
  output$o_porsi <- renderPlot({
    L <- lg()
    validate(need(ADA_OSM, tr("no_osm_file", L)))
    k <- osm_kota[!is.na(osm_kota$persen_halal), ]
    validate(need(nrow(k) > 0, tr("no_osm_sum", L)))
    ggplot(k, aes(x = reorder(kota, persen_halal), y = persen_halal)) +
      geom_col(width = 0.7, fill = VERANDA) +
      geom_text(aes(label = paste0(fmt(persen_halal, 1, L), "% (", fmt(halal, 0, L), " ",
                                   tr("o_of", L), " ", fmt(total_restoran, 0, L), ")")),
                hjust = -0.05, size = 3.6) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.75))) +
      coord_flip() +
      labs(x = NULL, y = tr("y_oporsi", L)) +
      theme_halal()
  })
  
  output$o_tbl <- renderDT({
    d <- osm_f()
    d <- d[, c("kota", "nama", "jenis", "masakan", "tanda_halal", "jalan", "nomor")]
    d$tanda_halal <- tv(d$tanda_halal, lg())
    names(d) <- c(tx("d_kota"), tx("o_name"), tx("o_type"), tx("o_cuisine"), tx("o_tag"),
                  tx("o_street"), tx("o_number"))
    datatable(d, rownames = FALSE, options = dt_opts(lg()))
  })
  
  # ============================================================ PELUANG BISNIS
  output$ui_biz <- renderUI({
    if (!ADA_BIZ) {
      return(box(width = 12, title = tx("m_biz"), tx("biz_missing")))
    }
    tagList(
      uiOutput("biz_kpi"),
      fluidRow(
        box(width = 12, title = tx("flt"),
            sliderInput("biz_min", tx("biz_min"), min = 1, max = 3,
                        value = keep("biz_min", 1), step = 1, width = "100%"))
      ),
      tags$h3(style = "margin:6px 0 14px;font-weight:800;", tx("biz_t_cards")),
      uiOutput("biz_cards"),
      fluidRow(
        box(width = 7, title = tx("biz_t_rank"), plotOutput("biz_rank", height = 460)),
        box(width = 5, title = tx("biz_t_count"), plotOutput("biz_count", height = 460))
      ),
      fluidRow(
        box(width = 12, title = tx("biz_t_cek"),
            DTOutput("biz_cek"), tags$small(tx("biz_cek_note")))
      ),
      fluidRow(box(width = 12, title = tx("biz_t_tbl"), DTOutput("biz_tbl")))
    )
  })
  
  biz_f <- reactive({
    req(ADA_BIZ, input$biz_min)
    d <- biz[biz$skor >= input$biz_min, ]
    d[order(-d$skor, d$no), ]
  })
  
  # Cek silang: angka yang dikutip di tabel peluang vs hitungan dari data dashboard
  cek_df <- reactive({
    g1 <- function(kol, th) tren[[kol]][tren$tahun == th][1]
    tot <- function(th) nilai("Total seluruh dunia", th)
    k <- data.frame(
      key = c("ck_n", "ck_cert", "ck_muslim", "ck_mid", "ck_andalu", "ck_madrid", "ck_catal",
              "ck_turki", "ck_saudi", "ck_s19", "ck_s25", "ck_tot25",
              "ck_sa22", "ck_sa24", "ck_ua22", "ck_ua24",
              "ck_g16a", "ck_g16b", "ck_g25a", "ck_g25b"),
      klaim = c(34, 23, 11, 24, 11, 8, 7,
                140, 98, 0.58, 1.04, 96.8,
                95, 202, 120, 201,
                650, 800, 1600, 1900),
      hitung = c(nrow(direktori),
                 sum(direktori$status_halal == "Tersertifikasi halal resmi"),
                 sum(direktori$status_halal == "Ramah Muslim (menu halal)"),
                 sum(direktori$tingkat_harga == "Menengah", na.rm = TRUE),
                 sum(direktori$wilayah == "Andalucia"),
                 sum(direktori$wilayah == "Comunidad de Madrid"),
                 sum(direktori$wilayah == "Cataluna"),
                 (nilai("Turki", 2025) / nilai("Turki", 2019) - 1) * 100,
                 (nilai("Arab Saudi", 2025) / nilai("Arab Saudi", 2019) - 1) * 100,
                 nilai(NEGARA_MUSLIM, 2019) / tot(2019) * 100,
                 nilai(NEGARA_MUSLIM, 2025) / tot(2025) * 100,
                 tot(2025) / 1e6,
                 nilai("Arab Saudi", 2022) / 1e3, nilai("Arab Saudi", 2024) / 1e3,
                 nilai("Uni Emirat Arab", 2022) / 1e3, nilai("Uni Emirat Arab", 2024) / 1e3,
                 g1("gerai_min", 2016), g1("gerai_max", 2016),
                 g1("gerai_min", 2025), g1("gerai_max", 2025)),
      dig = c(rep(0, 7), 0, 0, 2, 2, 1, rep(0, 8)),
      tol = c(rep(0, 7), rep(0.03, 13)),
      stringsAsFactors = FALSE
    )
    k$ok <- !is.na(k$hitung) & abs(k$hitung - k$klaim) <= k$tol * abs(k$klaim) + 1e-9
    k
  })
  
  output$biz_kpi <- renderUI({
    d <- biz_f()
    ck <- cek_df()
    tags$div(
      class = "kpi-grid",
      kpi(nrow(d), tx("biz_k1_l"), tf("biz_k1_n", nrow(biz))),
      kpi(sum(d$potensi == "Tinggi"), tx("biz_k2_l"), tx("biz_k2_n"), "pink"),
      kpi(sum(d$potensi == "Sedang-Tinggi"), tx("biz_k3_l"), tx("biz_k3_n"), "melon"),
      kpi(paste(sum(ck$ok), tx("of"), nrow(ck)), tx("biz_k4_l"), tx("biz_k4_n"))
    )
  })
  
  output$biz_rank <- renderPlot({
    L <- lg()
    d <- biz_f()
    validate(need(nrow(d) > 0, tr("no_match", L)))
    d <- biz_text(d, L)
    teks <- sapply(d$ide, function(x) paste(strwrap(x, 40), collapse = "\n"))
    d$lab <- factor(paste0(d$no, ". ", teks), levels = rev(paste0(d$no, ". ", teks)))
    d$pot_t <- tv(d$potensi, L)
    kunci <- c("Tinggi", "Sedang-Tinggi", "Sedang")
    ggplot(d, aes(x = lab, y = skor, fill = pot_t)) +
      geom_col(width = 0.7) +
      scale_fill_manual(values = setNames(WARNA_POT[kunci], tv(kunci, L)), name = NULL) +
      scale_y_continuous(breaks = 1:3, limits = c(0, 3),
                         labels = tv(c("Sedang", "Sedang-Tinggi", "Tinggi"), L),
                         expand = expansion(mult = c(0, 0.02))) +
      coord_flip() +
      labs(x = NULL, y = tr("biz_y_pot", L)) +
      theme_halal() +
      theme(axis.text.y = element_text(size = 9, lineheight = 0.9))
  })
  
  output$biz_count <- renderPlot({
    L <- lg()
    d <- biz_f()
    validate(need(nrow(d) > 0, tr("no_match", L)))
    kunci <- c("Sedang", "Sedang-Tinggi", "Tinggi")
    n <- as.integer(table(factor(d$potensi, levels = kunci)))
    h <- data.frame(pot = factor(tv(kunci, L), levels = tv(kunci, L)), n = n)
    ggplot(h, aes(x = pot, y = n, fill = pot)) +
      geom_col(width = 0.65, show.legend = FALSE) +
      geom_text(aes(label = n), vjust = -0.5, size = 4.2) +
      scale_fill_manual(values = setNames(WARNA_POT[kunci], tv(kunci, L))) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = tr("biz_y_n", L)) +
      theme_halal()
  })
  
  output$biz_cards <- renderUI({
    L <- lg()
    d <- biz_f()
    validate(need(nrow(d) > 0, tr("no_match", L)))
    d <- biz_text(d, L)
    fld <- function(cls, lbl, val) {
      tags$div(class = paste("sec", cls), tags$span(class = "lbl", lbl), tags$p(val))
    }
    tags$div(
      class = "biz-grid",
      lapply(seq_len(nrow(d)), function(i) {
        r <- d[i, ]
        pk <- if (r$potensi == "Tinggi") "pot-hi" else if (r$potensi == "Sedang-Tinggi") "pot-mh" else "pot-md"
        tags$div(
          class = paste("opp", pk),
          tags$span(class = paste("tag", pk),
                    paste0(sprintf(tr("biz_card_tag", L), r$no), " | ", tv(r$potensi, L))),
          tags$h4(r$ide),
          fld("s-red", tr("biz_f_masalah", L), r$masalah),
          fld("s-gold", tr("biz_f_target", L), r$target),
          fld("", tr("biz_f_model", L), r$model),
          fld("", tr("biz_f_alasan", L), r$alasan),
          tags$details(class = "more", tags$summary(tr("biz_f_risiko", L)), tags$p(r$risiko)),
          tags$details(class = "more", tags$summary(tr("biz_f_langkah", L)), tags$p(r$langkah))
        )
      })
    )
  })
  
  output$biz_cek <- renderDT({
    k <- cek_df()
    out <- data.frame(
      sapply(k$key, tx),
      mapply(function(x, d) ff(x, d), k$klaim, k$dig),
      mapply(function(x, d) ff(x, d), k$hitung, k$dig),
      ifelse(k$ok, tx("biz_ok"), tx("biz_diff")),
      stringsAsFactors = FALSE
    )
    names(out) <- c(tx("biz_c_ind"), tx("biz_c_klaim"), tx("biz_c_hitung"), tx("biz_c_status"))
    datatable(out, rownames = FALSE,
              options = list(dom = "t", ordering = FALSE, pageLength = 30, scrollX = TRUE)) %>%
      formatStyle(names(out)[4],
                  backgroundColor = styleEqual(c(tx("biz_ok"), tx("biz_diff")),
                                               c("#D6EBE9", "#F7DCDC")),
                  color = "#1F4745",
                  fontWeight = "bold")
  })
  
  output$biz_tbl <- renderDT({
    d <- biz_text(biz_f(), lg())
    out <- data.frame(d$no, d$ide, d$masalah, d$target, d$model, d$alasan,
                      tv(d$potensi, lg()), d$risiko, d$langkah, stringsAsFactors = FALSE)
    names(out) <- c(tx("biz_c_no"), tx("biz_c_ide"), tx("biz_f_masalah"), tx("biz_f_target"),
                    tx("biz_f_model"), tx("biz_f_alasan"), tx("biz_f_potensi"),
                    tx("biz_f_risiko"), tx("biz_f_langkah"))
    datatable(out, rownames = FALSE, options = dt_opts(lg()))
  })
  
  # ================================================================== REGRESI
  output$ui_reg <- renderUI({
    modes <- c("single", "pooled", "gerai")
    t19 <- nilai("Total seluruh dunia", 2019)
    t20 <- nilai("Total seluruh dunia", 2020)
    tagList(
      fluidRow(
        box(
          width = 4, title = tx("reg_set"),
          radioButtons("mode", tx("reg_type"),
                       choices = setNames(modes, c(tx("reg_m1"), tx("reg_m2"), tx("reg_m3"))),
                       selected = keep("mode", "single")),
          conditionalPanel(
            condition = "input.mode == 'single'",
            selectInput("reg_ent", tx("reg_ent"),
                        choices = setNames(reg_vals, lab_of(reg_vals, lg())),
                        selected = keep("reg_ent", "Inggris"))
          ),
          conditionalPanel(
            condition = "input.mode == 'pooled'",
            sliderInput("reg_min", tx("reg_min"), min = 0, max = MAXK,
                        value = keep("reg_min", 0), step = 50)
          ),
          sliderInput("reg_rng", tx("reg_rng"), min = min(TAHUN), max = max(TAHUN),
                      value = keep("reg_rng", range(TAHUN)), step = 1, sep = ""),
          sliderInput("alpha", tx("reg_alpha"), min = 0.01, max = 0.10,
                      value = keep("alpha", 0.05), step = 0.01),
          checkboxInput("reg_covid", tx("reg_covid"), keep("reg_covid", TRUE)),
          helpText(tf("reg_help", ff((1 - t20 / t19) * 100, 0)))
        ),
        box(width = 8, title = tx("plot"), plotOutput("p_reg", height = 400))
      ),
      fluidRow(
        box(width = 6, title = tx("reg_sum"), verbatimTextOutput("s_reg")),
        box(width = 6, title = tx("reg_read"), textOutput("i_reg"))
      )
    )
  })
  
  reg_model <- reactive({
    req(input$mode, input$reg_rng)
    rng <- input$reg_rng
    keluar <- if (isTRUE(input$reg_covid)) TAHUN_PANDEMI else integer(0)
    yrs <- setdiff(TAHUN[TAHUN >= rng[1] & TAHUN <= rng[2]], keluar)
    if (input$mode == "single") {
      req(input$reg_ent)
      d <- dat[dat$negara_id == input$reg_ent & !is.na(dat$jumlah) & dat$tahun %in% yrs, ]
      validate(need(nrow(d) >= 3, tx("reg_few")))
      list(type = "single", data = d, model = lm(jumlah ~ tahun, data = d))
    } else if (input$mode == "pooled") {
      req(input$reg_min)
      d <- dat[dat$kategori %in% c("Negara", "Kelompok negara") &
                 is.na(dat$induk) & !is.na(dat$jumlah) & dat$tahun %in% yrs, ]
      jml <- table(d$negara_id)
      lengkap <- names(jml)[jml == length(yrs)]
      d <- d[d$negara_id %in% lengkap, ]
      rata <- tapply(d$jumlah, d$negara_id, mean)
      d <- d[d$negara_id %in% names(rata)[rata >= input$reg_min * 1e3], ]
      validate(need(length(yrs) >= 2 && length(unique(d$negara_id)) >= 2, tx("reg_few2")))
      list(type = "pooled", data = d,
           model = lm(log(jumlah) ~ tahun + negara_id, data = d))
    } else {
      d <- gt[gt$tahun %in% yrs, ]
      validate(need(nrow(d) >= 3, tx("reg_few")))
      d$turis_juta <- d$jumlah / 1e6
      list(type = "gerai", data = d, model = lm(gerai_tengah ~ turis_juta, data = d))
    }
  })
  
  output$p_reg <- renderPlot({
    L <- lg()
    r <- reg_model()
    d <- r$data
    if (r$type == "single") {
      ggplot(d, aes(x = tahun, y = jumlah / 1e6)) +
        geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = MID) +
        geom_point(size = 3.5, color = CUPID) +
        scale_x_continuous(breaks = TAHUN) +
        labs(x = tr("year", L), y = tr("y_mil", L), title = lab_of(input$reg_ent, L)) +
        theme_halal()
    } else if (r$type == "pooled") {
      ggplot(d, aes(x = tahun, y = jumlah / 1e6, group = negara_id)) +
        geom_line(color = MID, alpha = 0.6) +
        geom_point(color = CUPID, size = 2) +
        scale_y_log10() +
        scale_x_continuous(breaks = TAHUN) +
        labs(x = tr("year", L), y = tr("reg_y_log", L), title = tr("reg_pool_title", L)) +
        theme_halal()
    } else {
      ggplot(d, aes(x = turis_juta, y = gerai_tengah, label = tahun)) +
        geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = MID) +
        geom_point(size = 3.5, color = CUPID) +
        geom_text(vjust = -1, size = 3.8, color = INK) +
        labs(x = tr("reg_g_x", L), y = tr("reg_g_y", L), title = tr("reg_g_t", L)) +
        theme_halal()
    }
  })
  
  output$s_reg <- renderPrint({
    summary(reg_model()$model)
  })
  
  output$i_reg <- renderText({
    r <- reg_model()
    req(input$alpha)
    s <- summary(r$model)
    nama_koef <- if (r$type == "gerai") "turis_juta" else "tahun"
    b <- coef(r$model)[[nama_koef]]
    p <- tryCatch(s$coefficients[nama_koef, "Pr(>|t|)"], error = function(e) NA_real_)
    a <- input$alpha
    sig <- if (is.na(p)) {
      tx("sig_na")
    } else if (p < a) {
      tf("sig_yes", ff(a * 100, 0), ff(p, 3))
    } else {
      tf("sig_no", ff(a * 100, 0), ff(p, 3))
    }
    r2 <- ff(s$r.squared, 3)
    n_obs <- nrow(r$data)
    catatan <- if (isTRUE(input$reg_covid)) tx("ri_excl") else tx("ri_incl")
    isi <- if (r$type == "single") {
      tf("ri_single", n_obs, if (b >= 0) tx("dir_up") else tx("dir_dn"), ff(abs(b)), sig, r2)
    } else if (r$type == "pooled") {
      g <- (exp(b) - 1) * 100
      tf("ri_pooled", length(unique(r$data$negara_id)),
         if (g >= 0) tx("dir_up") else tx("dir_dn"), ff(abs(g), 1), sig, r2)
    } else {
      tf("ri_gerai", ff(b, 1), n_obs, sig, r2)
    }
    paste0(isi, catatan)
  })
  
  # ============================================================ CATATAN DATA
  output$ui_cat <- renderUI({
    box(
      width = 12, title = tx("m_cat"),
      tags$h4(tx("cat_h1")), tags$p(tx("cat_p1")), tags$p(tx("cat_p2")),
      tags$h4(tx("cat_h2")), tags$p(tx("cat_p3")), tags$p(tx("cat_p4")), tags$p(tx("cat_p5")),
      tags$h4(tx("cat_h3")), tags$p(tx("cat_p6")), tags$p(tx("cat_p7")),
      tags$h4(tx("cat_h4")), tags$p(tx("cat_p8")), tags$p(tx("cat_p9")),
      if (ADA_JURNAL) {
        tagList(tags$h4(tx("cat_h5")), tags$p(tf("cat_p10", nrow(jurnal), N_JUDUL_SAJA)))
      },
      if (ADA_BIZ) {
        tagList(tags$h4(tx("cat_h7")), tags$p(tf("cat_p12", nrow(biz))))
      },
      tags$h4(tx("cat_h6")), tags$p(tx("cat_p11"))
    )
  })
}

shinyApp(ui, server)