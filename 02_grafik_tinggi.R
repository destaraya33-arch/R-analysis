Tinggi_SPSS <- data %>%
  group_by(`Jenis Tumbuhan`, Individu) %>%
  summarise(
    M1 = mean(`Tinggi Tumbuhan`[Minggu == 1], na.rm = TRUE),
    M2 = mean(`Tinggi Tumbuhan`[Minggu == 2], na.rm = TRUE),
    M3 = mean(`Tinggi Tumbuhan`[Minggu == 3], na.rm = TRUE),
    M4 = mean(`Tinggi Tumbuhan`[Minggu == 4], na.rm = TRUE),
    M5 = mean(`Tinggi Tumbuhan`[Minggu == 5], na.rm = TRUE),
    Std_Deviation = sd(`Tinggi Tumbuhan`, na.rm = TRUE),
    N = n(),
    .groups="drop"
  )

View(Tinggi_SPSS)

Grafik_Tinggi <- Tinggi_SPSS %>%
  group_by(`Jenis Tumbuhan`) %>%
  summarise(
    M1 = mean(M1, na.rm=TRUE),
    M2 = mean(M2, na.rm=TRUE),
    M3 = mean(M3, na.rm=TRUE),
    M4 = mean(M4, na.rm=TRUE),
    M5 = mean(M5, na.rm=TRUE)
  )

View(Grafik_Tinggi)

grafik_tinggi <- Grafik_Tinggi %>%
  pivot_longer(
    cols = M1:M5,
    names_to = "Minggu",
    values_to = "Tinggi"
  )
ggplot(
  grafik_tinggi,
  aes(
    x = Minggu,
    y = Tinggi,
    group = `Jenis Tumbuhan`,
    color = `Jenis Tumbuhan`
  )
)+
  geom_line(linewidth = 1)+
  geom_point(size = 3)+
  labs(
    title = "Tinggi Tanaman",
    x = "Minggu",
    y = "Rata-rata Tinggi"
  )+
  theme_classic()