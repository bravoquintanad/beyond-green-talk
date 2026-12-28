# ============================================================================
# 00_Descarga_LSEG_controles_USD.py
#
# Propósito
#   Descargar desde LSEG Workspace (CodeBook, librería eikon) los controles
#   financieros de las 278 empresas con los montos expresados en dólares (USD),
#   para que el tamaño (log de activos totales) y la capitalización de mercado
#   sean comparables entre empresas de distintos países.
#
#   Se usan los mismos campos y fechas que la descarga en moneda local, con el
#   parámetro adicional 'Curn': 'USD'.
#
# Requisitos: acceso propio a LSEG Workspace. La app key se lee de la variable
#   de entorno EIKON_APP_KEY (no se escribe en el código).
# Salida: controles_financieros_278_usd.csv, que debe ubicarse en
#   01_inputs_congelados/finanzas/ antes de correr 19_Tamano_en_USD_R_RStudio.R.
# ============================================================================

import os
import pandas as pd
import eikon as ek

ek.set_app_key(os.environ["EIKON_APP_KEY"])

rics = pd.read_csv("identifiers/firms.csv")["RIC"].dropna().unique().tolist()
batch_size = 50

fields_usd = ["TR.NetIncome.date", "TR.TotalAssetsReported", "TR.CompanyMarketCap"]
params_usd = {"SDate": "2011-01-01", "EDate": "2023-12-31", "Frq": "FY", "Curn": "USD"}

res_usd = []
for i in range(0, len(rics), batch_size):
    batch = rics[i:i + batch_size]
    df_b, err = ek.get_data(batch, fields_usd, params_usd)
    res_usd.append(df_b)

usd = pd.concat(res_usd, ignore_index=True)
usd.columns = ["RIC", "Date", "TotalAssets_USD", "MarketCap_USD"]
usd["Year"] = pd.to_datetime(usd["Date"]).dt.year
usd = usd[usd["Year"].between(2011, 2023)]
usd.to_csv("controles_financieros_278_usd.csv", index=False)
print(usd.shape, usd["RIC"].nunique())
