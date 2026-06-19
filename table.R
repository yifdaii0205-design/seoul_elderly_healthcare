
# ==============================================================================
# 📊 2026首尔养老大屏 - DT表格（自然断点法 5 级 + 6-class Reds 精选 5 色版）
# ==============================================================================

if (!requireNamespace("DT", quietly = TRUE)) install.packages("DT")
if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
if (!requireNamespace("sf", quietly = TRUE)) install.packages("sf")
if (!requireNamespace("classInt", quietly = TRUE)) install.packages("classInt")

library(DT)
library(readxl)
library(sf)
library(dplyr)
library(classInt)

# 1. 读取表格数据与地理边界 (保持不动)
file_path <- "D:/Study/AI_class/26.1lastpre/seoul_table_2026.xlsx"
seoul_data <- read_excel(file_path)
seoul_data$district <- gsub(" ", "", seoul_data$district) 

# 读取地图提取各行政区的中心坐标 (保持不动)
seoul_shp_raw <- sf::st_read("D:/Study/AI_class/26.1lastpre/seoul.shp", quiet = TRUE)
seoul_districts_geo <- sf::st_transform(seoul_shp_raw, crs = 4326)
name_col_geo <- names(seoul_districts_geo)[sapply(seoul_districts_geo, function(col) any(grepl("구", col)))]
seoul_districts_geo$standard_name <- gsub(" ", "", if(length(name_col_geo) > 0) seoul_districts_geo[[name_col_geo[1]]] else seoul_districts_geo[[1]])

suppressWarnings({
  centroids_geo <- sf::st_centroid(seoul_districts_geo)
})
centroid_coords_geo <- sf::st_coordinates(centroids_geo)
seoul_districts_geo$lon_center <- centroid_coords_geo[, 1]
seoul_districts_geo$lat_center <- centroid_coords_geo[, 2]

# 2. 预处理：老龄化率转换 (保持不动)
if (max(seoul_data$elderly_rate, na.rm = TRUE) > 1) {
  seoul_data$elderly_rate <- seoul_data$elderly_rate / 100
}

danger_threshold <- 1000

# 精准关联地理坐标
final_table_data <- seoul_data %>%
  left_join(seoul_districts_geo %>% st_drop_geometry() %>% select(standard_name, lon_center, lat_center), by = c("district" = "standard_name")) %>%
  as.data.frame()

# ==============================================================================
# 🎯 核心定制：自然断点法（Jenks）5 级化 + 纯红 5 色映射
# ==============================================================================
# 1. 精准应用你挑选的 6-class Reds 中的 5 款高清无白光干扰色号
custom_reds_colors <- c("#fcbba1", "#fc9272", "#fb6a4a", "#de2d26", "#a50f15")

# 2. 保持 5 级分类 (n = 5)
scores <- as.numeric(final_table_data$deficit_score)
jenks_breaks <- classInt::classIntervals(scores, n = 5, style = "jenks")

# 3. 打上 1-5 分类标签并绑定新色彩
final_table_data <- final_table_data %>%
  mutate(
    jenks_class = classInt::findCols(jenks_breaks),
    jenks_color = custom_reds_colors[jenks_class]
  )

# 4. 组装前端数据集
formatted_data <- final_table_data %>%
  select(district, elderly, elderly_rate, facilities, deficit_score, 
         lon_center, lat_center, jenks_class, jenks_color)

# ==============================================================================
# 4. 构建表格
# ==============================================================================
interactive_table <- datatable(
  formatted_data, 
  rownames = FALSE,          
  filter = 'none', 
  elementId = "seoul_2026_dt_table", 
  escape = FALSE, 
  options = list(
    pageLength = 25, 
    dom = 'ft', 
    autoWidth = FALSE,  
    order = list(list(4, 'desc')), 
    columnDefs = list(
      list(targets = 0, title = "行政区", width = '15%'),
      list(targets = 1, title = "老年人口数", width = '20%'),      
      
      # 🎯 微型饼图
      list(
        targets = 2, 
        title = "老龄化率",
        width = '20%',
        render = JS("
          function(data, type, row, meta) {
            if (type === 'display') {
              var rate = parseFloat(data);
              if (isNaN(rate)) return data;
              
              var percent = (rate * 100).toFixed(2);
              var deg = percent * 3.6; 
              
              var pieStyle = 'width:24px; height:24px; border-radius:50%; ' +
                             'background: conic-gradient(#D97706 0deg ' + deg + 'deg, #E2E8F0 ' + deg + 'deg 360deg); ' +
                             'display:inline-block; flex-shrink:0; box-shadow: 0 1px 3px rgba(0,0,0,0.15);';
              
              return '<div style=\"display:flex; align-items:center; justify-content:center; gap:12px; width:100%;\">' +
                       '<span style=\"' + pieStyle + '\"></span>' +
                       '<span style=\"color:#1E293B; font-family:Malgun Gothic, Arial, sans-serif; font-size:12px; font-weight:bold;\">' + percent + '%</span>' +
                     '</div>';
            }
            return data;
          }
        ")
      ),
      
      list(targets = 3, title = "养老设施数", width = '15%'),
      
      # 🎯 【纯红5色进化】小人图案数量保持 1~5，颜色完美切换为 Reds 系列
      list(
        targets = 4, 
        title = "资源赤字得分",
        width = '30%',
        render = JS("
          function(data, type, row, meta) {
            if (type === 'display') {
              var score = parseFloat(data);
              if (isNaN(score)) return data;
              
              // 获取 1-5 的分类并渲染对应数量的小人
              var iconCount = parseInt(row[7]); 
              var iconColor = row[8];          
              
              var icons = '';
              var emojiStyle = 'background: ' + iconColor + '; -webkit-background-clip: text; -webkit-text-fill-color: transparent; color: transparent; font-size:14px; margin-right:-2px; display:inline-block;';
              
              for (var i = 0; i < iconCount; i++) {
                icons += '<span style=\"' + emojiStyle + '\">👤</span>';
              }
              
              return '<div style=\"display:flex; align-items:center; justify-content:flex-end; gap:12px; width:100%; padding-right:10px;\">' +
                       '<span style=\"display:inline-block; line-height:1; white-space:nowrap;\">' + icons + '</span>' +
                       '<b style=\"color:' + iconColor + '; text-align:right; font-size:12px; min-width:50px; display:inline-block;\">' + score.toFixed(2) + '</b>' +
                     '</div>';
            }
            return data;
          }
        ")
      ),
      
      # 💡 完美隐藏辅助列
      list(targets = c(5, 6, 7, 8), visible = FALSE) 
    ),
    initComplete = JS(
      "function(settings, json) {",
      "$(this.api().table().node()).css({ 'table-layout': 'auto', 'width': '100% !important', 'min-width': '0px !important', 'background-color': '#FFFFFF' , 'cursor': 'pointer'});",
      "$(this.api().table().container()).css({ 'font-family': 'Malgun Gothic, Arial, sans-serif', 'font-size': '12px', 'color': '#1E293B', 'overflow': 'hidden !important' });",
      "$(this.api().table().container()).parents().css({ 'overflow-x': 'hidden !important', 'max-width': '100% !important' });",
      "$(this.api().table().header()).find('th').css({ 'padding': '8px 10px', 'font-size': '12px', 'color': '#1E293B', 'font-weight': 'bold', 'border': '1px solid #E2E8F0', 'background-color': '#F8FAFC', 'text-align': 'center' });",
      "$(this.api().table().body()).find('td').css({ 'padding': '6px 10px', 'color': '#334155', 'vertical-align': 'middle', 'border': '1px solid #E2E8F0', 'background-color': '#FFFFFF', 'font-family': 'Malgun Gothic, Arial, sans-serif' });",
      "$(this.api().table().body()).find('td:nth-child(1), td:nth-child(2), td:nth-child(3), td:nth-child(4)').css({ 'text-align': 'center' });",
      "$('.dataTables_filter label').css({'color': '#64748B', 'font-size': '12px'});",
      "$('.dataTables_filter input').css({ 'font-size': '11px', 'color': '#1E293B', 'background-color': '#F1F5F9', 'border': '1px solid #CBD5E1', 'border-radius': '4px', 'height': '22px' });",
      "}"
    )
  )
) %>%
  formatCurrency('elderly', currency = "", interval = 3, mark = ",", digits = 0, before = FALSE) %>%
  formatStyle('district', valueColumns = 'deficit_score', target = 'row', backgroundColor = styleInterval(danger_threshold, c('transparent', '#FEF2F2')), fontWeight = styleInterval(danger_threshold, c('normal', 'bold'))) %>%
  formatStyle(c('district', 'elderly'), valueColumns = 'deficit_score', color = styleInterval(danger_threshold, c('#334155', '#991B1B')))

interactive_table