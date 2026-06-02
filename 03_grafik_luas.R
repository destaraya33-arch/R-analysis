Luas_SPSS <- data %>%
  group_by(`Jenis Tumbuhan`, Individu) %>%
  summarise(
    M1 = mean(Penutupan[Minggu == 1], na.rm = TRUE),
    M2 = mean(Penutupan[Minggu == 2], na.rm = TRUE),
    M3 = mean(Penutupan[Minggu == 3], na.rm = TRUE),
    M4 = mean(Penutupan[Minggu == 4], na.rm = TRUE),
    M5 = mean(Penutupan[Minggu == 5], na.rm = TRUE),
    Std_Deviation = sd(Penutupan, na.rm = TRUE),
    N = n(),
    .groups = "drop"
  )

View(Luas_SPSS)

Grafik_Luas <- Luas_SPSS %>%
  group_by(`Jenis Tumbuhan`) %>%
  summarise(
    M1 = mean(M1, na.rm=TRUE),
    M2 = mean(M2, na.rm=TRUE),
    M3 = mean(M3, na.rm=TRUE),
    M4 = mean(M4, na.rm=TRUE),
    M5 = mean(M5, na.rm=TRUE)
  )

View(Grafik_Luas)

Plot_Luas <- Grafik_Luas %>%
  pivot_longer(
    cols = M1:M5,
    names_to = "Minggu",
    values_to = "Luas"
  )
ggplot(
  Plot_Luas,
  aes(
    x = Minggu,
    y = Luas,
    group = `Jenis Tumbuhan`,
    color = `Jenis Tumbuhan`
  )
) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  labs(
    title = "Luas Penutupan Tumbuhan",
    x = "Minggu Pengamatan",
    y = "Luas Penutupan (cm²)"
  ) +
  theme_classic()