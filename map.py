from mpl_toolkits.basemap import Basemap
import matplotlib.pyplot as plt
import pandas as pd
import matplotlib.colors as mcolors

# wczytaj dane
df = pd.read_csv("data.csv")

# wybierz rok (opcjonalnie)
df = df[df["year"] == 2018]

# wybierz zmienną do wizualizacji
variable = "INCOME"

# mapa
fig, ax = plt.subplots(figsize=(15, 10))
m = Basemap()

# shapefile (bez .shp!)
m.readshapefile(
    "ne_110m_admin_0_countries",
    "countries",
    drawbounds=True
)

# słownik: ISO_A3 → wartość
data_dict = dict(zip(df["Country.Code"], df[variable]))

# normalizacja kolorów
norm = mcolors.Normalize(
    vmin=df[variable].min(),
    vmax=df[variable].max()
)

# rysowanie krajów
for info, shape in zip(m.countries_info, m.countries):
    iso = info["ISO_A3"]

    value = data_dict.get(iso)

    if value is None:
        color = "lightgrey"  # brak danych
    else:
        color = plt.cm.OrRd(norm(value))

    poly = plt.Polygon(shape, facecolor=color, edgecolor="black")
    ax.add_patch(poly)

plt.title(f"Mapa świata ({variable}, 2018)", fontsize=15)
plt.axis("off")

# legenda (colorbar)
sm = plt.cm.ScalarMappable(cmap="OrRd", norm=norm)
sm.set_array([])
cbar = plt.colorbar(sm, ax=ax, fraction=0.03, pad=0.04)
cbar.set_label(variable)

plt.show()