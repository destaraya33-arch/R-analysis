Jumlah_SPSS <- data %>%
  group_by(`Jenis Tumbuhan`, Individu) %>%
  summarise(
    M1 = mean(Jumlah[Minggu == 1], na.rm = TRUE),
    M2 = mean(Jumlah[Minggu == 2], na.rm = TRUE),
    M3 = mean(Jumlah[Minggu == 3], na.rm = TRUE),
    M4 = mean(Jumlah[Minggu == 4], na.rm = TRUE),
    M5 = mean(Jumlah[Minggu == 5], na.rm = TRUE),
    Std_Deviation = sd(Jumlah, na.rm = TRUE),
    N = n(),
    .groups = "drop"
  )

View(Jumlah_SPSS)

Grafik_Jumlah <- Jumlah_SPSS %>%
  group_by(`Jenis Tumbuhan`) %>%
  summarise(
    M1 = mean(M1, na.rm=TRUE),
    M2 = mean(M2, na.rm=TRUE),
    M3 = mean(M3, na.rm=TRUE),
    M4 = mean(M4, na.rm=TRUE),
    M5 = mean(M5, na.rm=TRUE)
  )

View(Grafik_Jumlah)

Plot_Jumlah <- Grafik_Jumlah %>%
  pivot_longer(
    cols = M1:M5,
    names_to = "Minggu",
    values_to = "Jumlah"
  )
ggplot(
  Plot_Jumlah,
  aes(
    x = Minggu,
    y = Jumlah,
    group = `Jenis Tumbuhan`,
    color = `Jenis Tumbuhan`
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  labs(
    title = "Jumlah Individu Tumbuhan",
    x = "Minggu Pengamatan",
    y = "Jumlah Individu"
  ) +
  theme_classic()