library(tidyverse)
library(readxl)
library(sf)

# ==============================================================================
# 1. 固化首尔 25 区官方土地面积 (精准修正：서대门구 -> 서대문구)
# ==============================================================================
seoul_area_db <- tibble(
  district = c("종로구", "중구", "용산구", "성동구", "광진구", "동대문구", "중랑구", 
               "성북구", "강북구", "도봉구", "노원구", "은평구", "서대문구", "마포구", 
               "양천구", "강서구", "구로구", "금천구", "영등포구", "동작구", "관악구", 
               "서초구", "강남구", "송파구", "강동구"),
  area_km2 = c(23.91, 9.96, 21.87, 16.86, 17.06, 14.22, 18.50, 
               24.58, 23.60, 20.66, 35.44, 29.71, 17.63, 23.85, 
               17.41, 41.44, 20.12, 13.02, 24.55, 16.35, 29.57, 
               46.98, 39.50, 33.87, 24.59)
) %>% 
  mutate(district = trimws(district))

# ==============================================================================
# 2. 读取你的 Excel 宽表并拧成长表
# ==============================================================================
raw_wide <- read_excel("D:/Study/AI_class/26.1lastpre/seoul_elderly_wide.xlsx")
colnames(raw_wide)[1] <- "district" 

elderly_long <- raw_wide %>%
  filter(!district %in% c("합계", "본청", "계")) %>%
  mutate(district = trimws(as.character(district))) %>% 
  pivot_longer(
    cols = c("2020", "2021", "2022", "2023", "2024","2025"),
    names_to = "year", values_to = "elderly"
  ) %>%
  mutate(year = as.numeric(year), elderly = as.numeric(elderly)) %>%
  left_join(seoul_area_db, by = "district") %>%
  mutate(elderly_density = round(elderly / area_km2, 1))

# ==============================================================================
# 3. 在线下载首尔市地图 (GeoJSON)
# ==============================================================================
geojson_url <- "https://raw.githubusercontent.com/southkorea/seoul-maps/master/kostat/2013/json/seoul_municipalities_geo_simple.json"
seoul_geo <- st_read(geojson_url, options = "ENCODING=UTF-8") %>% 
  rename(district = name) %>% 
  mutate(district = trimws(as.character(district)))

# ==============================================================================
# 4. 合体
# ==============================================================================
seoul_map_final_data <- elderly_long %>% 
  left_join(seoul_geo, by = "district") %>% 
  st_as_sf()

saveRDS(seoul_map_final_data, "D:/Study/AI_class/26.1lastpre/seoul_map_elderly_data.rds")
print("🎉 满血版 .rds 数据源已完美重新生成！")