# =========================================================================
# 1. 加载必要的工具包
# =========================================================================
library(readxl)
library(leaflet)
library(dplyr)
library(sf)
library(htmlwidgets)

# =========================================================================
# 2. 基础路径配置与数据清洗
# =========================================================================
base_dir      <- "D:/Study/AI_class/26.1lastpre/"
path_hospital <- paste0(base_dir, "hospital.xlsx")
path_clinic   <- paste0(base_dir, "clinic.xlsx")
path_shp      <- paste0(base_dir, "seoul.shp")

hospitals_raw <- read_excel(path_hospital)
clinics_raw   <- read_excel(path_clinic) %>% 
  filter(!is.na(lng) & !is.na(lat)) %>% 
  distinct(lng, lat, .keep_all = TRUE)

# =========================================================================
# 3. 物理纠偏与对齐
# =========================================================================
cat("--- 正在读取并物理校正本地 seoul.shp 行政边界... --- \n")
seoul_shp_raw <- st_read(path_shp, quiet = TRUE)
seoul_districts <- st_transform(seoul_shp_raw, crs = 4326)

name_col <- names(seoul_districts)[sapply(seoul_districts, function(col) any(grepl("구", col)))]
if(length(name_col) > 0) {
  seoul_districts <- seoul_districts %>% mutate(standard_name = .[[name_col[1]]])
} else {
  seoul_districts <- seoul_districts %>% mutate(standard_name = .[[1]])
}

seoul_districts <- seoul_districts %>% 
  mutate(district_id = paste0("dist_", row_number()))

district_mapping <- seoul_districts %>% 
  st_drop_geometry() %>% 
  select(district_name = standard_name, district_id)

hospitals <- hospitals_raw %>% left_join(district_mapping, by = c("district" = "district_name"))
clinics   <- clinics_raw %>% left_join(district_mapping, by = c("district" = "district_name"))

# =========================================================================
# 4. 动态计算圆圈半径
# =========================================================================
get_radius <- function(area_vector, min_r = 3, max_r = 20) {
  area_num <- as.numeric(area_vector)
  area_num[is.na(area_num)] <- min(area_num, na.rm = TRUE)
  scaled <- sqrt(area_num)
  if (max(scaled) == min(scaled)) return(rep(min_r, length(area_num)))
  return(min_r + (scaled - min(scaled)) / (max(scaled) - min(scaled)) * (max_r - min_r))
}
hospitals$radius_size <- get_radius(hospitals$area, min_r = 5, max_r = 22)
clinics$radius_size   <- get_radius(clinics$area, min_r = 3, max_r = 15)

# =========================================================================
# 5. 安全创建原生的 HTML 悬停标签
# =========================================================================
make_clean_label <- function(df) {
  labels <- vector("list", nrow(df))
  for(i in 1:nrow(df)) {
    name_val    <- ifelse(is.na(df$name[i]), "未知", as.character(df$name[i]))
    variety_val <- ifelse(is.na(df$variety[i]), "未知", as.character(df$variety[i]))
    area_val    <- ifelse(is.na(df$area[i]), "未知", paste0(df$area[i], " ㎡"))
    addr_val    <- ifelse(is.na(df$address[i]), "未知", as.character(df$address[i]))
    num_val     <- ifelse(is.na(df$number[i]), "无", as.character(df$number[i]))
    
    labels[[i]] <- htmltools::HTML(paste0(
      "<strong>名称:</strong> ", name_val, "<br/>",
      "<strong>类型:</strong> ", variety_val, "<br/>",
      "<strong>面积:</strong> ", area_val, "<br/>",
      "<strong>地址:</strong> ", addr_val, "<br/>",
      "<strong>电话:</strong> ", num_val
    ))
  }
  return(labels)
}

hospital_labels <- make_clean_label(hospitals)
clinic_labels   <- make_clean_label(clinics)

# =========================================================================
# 6. 地图纯静态渲染与丝滑 JavaScript 交互控制
# =========================================================================
map <- leaflet() %>%
  addProviderTiles(providers$CartoDB.Positron) %>%
  
  # 6.1 绘制行政区划面（允许使用 highlightOptions）
  addPolygons(
    data = seoul_districts,
    weight = 1.5, color = "#555555", fillColor = "#666666", fillOpacity = 0.12,         
    highlightOptions = highlightOptions(weight = 3, color = "#000000", fillOpacity = 0.2),
    label = ~standard_name, 
    labelOptions = labelOptions(style = list("font-size"="13px", "font-weight"="bold")),
    group = "首尔本地区划"
  ) %>%
  
  # 6.2 绘制医院点（移除错误的 highlightOptions）
  addCircleMarkers(
    data = hospitals, lng = ~lng, lat = ~lat, radius = ~radius_size,       
    color = "#1E88E5", fillColor = "#1E88E5", fillOpacity = 0.6, stroke = TRUE, weight = 1,
    label = hospital_labels, 
    labelOptions = labelOptions(style = list("font-size"="12px")),
    group = "医院 (Hospital)"
  ) %>%
  
  # 6.3 绘制诊所点（移除错误的 highlightOptions）
  addCircleMarkers(
    data = clinics, lng = ~lng, lat = ~lat, radius = ~radius_size,       
    color = "#FF5722", fillColor = "#FF5722", fillOpacity = 0.5, stroke = TRUE, weight = 1,
    label = clinic_labels, 
    labelOptions = labelOptions(style = list("font-size"="12px")),
    group = "诊所 (Clinic)"
  ) %>%
  
  # 6.4 注入底层 JS 监听，实现完美无Bug的丝滑放大与置顶
  htmlwidgets::onRender("
    function(el, x) {
      // 获取地图上所有的圆形标记 (CircleMarkers)
      this.eachLayer(function(layer) {
        if (layer instanceof L.CircleMarker && !(layer instanceof L.Polygon)) {
          
          // 备用原本的样式，以便鼠标移出时完美恢复
          var origWeight = layer.options.weight;
          var origOpacity = layer.options.fillOpacity;
          var origColor = layer.options.color;
          var origRadius = layer.options.radius;

          // 鼠标移入 (Hover) 丝滑放大
          layer.on('mouseover', function(e) {
            this.setStyle({
              weight: 4,                  // 边框加粗
              fillOpacity: 0.9,           // 颜色变实
              radius: origRadius + 3      // 半径直接物理放大 3 个像素！
            });
            this.bringToFront();          // 确保悬停点浮动到最上层，不被遮挡
          });

          // 鼠标移出恢复原状
          layer.on('mouseout', function(e) {
            this.setStyle({
              weight: origWeight,
              fillOpacity: origOpacity,
              radius: origRadius
            });
          });
        }
      });
    }
  ")

# =========================================================================
# 7. 展现最稳健纯净的地图
# =========================================================================
map