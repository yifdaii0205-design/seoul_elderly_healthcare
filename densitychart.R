library(dplyr)
library(sf)
library(echarts4r)
library(jsonlite)
library(htmlwidgets)
library(htmltools)

# ==============================================================================
# 1. 读取并清洁数据 (严格不动)
# ==============================================================================
file_path <- "D:/Study/AI_class/26.1lastpre/seoul_map_elderly_data.rds"
seoul_data <- readRDS(file_path)

seoul_data <- seoul_data %>% 
  filter(year %in% 2020:2025) %>% 
  mutate(
    district = trimws(as.character(district)),
    year = as.numeric(year)
  ) %>% 
  arrange(year, district)

years_list <- 2020:2025

global_min_density <- min(seoul_data$elderly_density, na.rm = TRUE)
global_max_density <- max(seoul_data$elderly_density, na.rm = TRUE)
step_len <- (global_max_density - global_min_density) / 5

orrd_colors <- c("#fef0d9", "#fdcc8a", "#fc8d59", "#e34a33", "#b30000")

# ==============================================================================
# 2. 提取标准的 GeoJSON 底图 (严格不动)
# ==============================================================================
geo_sample <- seoul_data %>% filter(year == 2020)
temp_json <- tempfile(fileext = ".json")
sf::st_write(geo_sample, temp_json, driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE)
seoul_geojson <- jsonlite::fromJSON(temp_json, simplifyVector = FALSE)

for(i in 1:length(seoul_geojson$features)) {
  curr_district <- trimws(as.character(seoul_geojson$features[[i]]$properties$district))
  seoul_geojson$features[[i]]$id <- curr_district
  seoul_geojson$features[[i]]$properties$name <- curr_district
}

# ==============================================================================
# 3. 将 6 年 data 打包 (严格不动)
# ==============================================================================
map_master_data <- list()
for(y in years_list) {
  y_data <- seoul_data %>% filter(year == y)
  density_pairs <- lapply(1:nrow(y_data), function(i) {
    list(name = y_data$district[i], value = y_data$elderly_density[i])
  })
  
  breaks <- seq(global_min_density, global_max_density, length.out = 6)
  counts <- hist(y_data$elderly_density, breaks = breaks, plot = FALSE)$counts
  
  map_master_data[[as.character(y)]] <- list(
    density = density_pairs,
    count_lookup = setNames(as.list(y_data$elderly), y_data$district),
    hist_counts = counts  
  )
}
master_data_json <- jsonlite::toJSON(map_master_data, auto_unbox = TRUE)

# ==============================================================================
# 4. 配置 ECharts 核心参数 (精调色块、直方图完美融入左上角的原有完美边框)
# ==============================================================================
init_counts <- map_master_data[["2020"]]$hist_counts

my_option <- list(
  # 🎯 核心微调：让直方图下沉到框内最底部，释放上方空间
  grid = list(
    left = "38px",      # 【微调】向左微调，配合 155px 的框宽水平居中
    top = "142px",      # 【已调好】直方图完美落脚在框内最底部 (距离网页顶部 142px)
    width = "100px",
    height = "26px",    # 紧凑直方图高度，确保不溢出 165px 的总框高
    containLabel = FALSE,
    z = 10              
  ),
  xAxis = list(
    type = "category",
    data = c("1", "2", "3", "4", "5"), 
    axisLabel = list(show = FALSE),     
    axisTick = list(show = FALSE),
    axisLine = list(lineStyle = list(color = "#cbd5e1"))
  ),
  yAxis = list(
    type = "value",
    max = 12,                                
    splitLine = list(
      show = TRUE, 
      lineStyle = list(color = "#e2e8f0", type = "solid") 
    ),     
    axisLabel = list(fontSize = 9, color = "#64748b", margin = 4),
    axisLine = list(show = TRUE, lineStyle = list(color = "#cbd5e1"))
  ),
  series = list(
    # 地图（保持 50% 50% 正中间不动）
    list(
      id = "seoul_main_map",
      name = "首尔市老人密度",
      type = "map",
      map = "Seoul",
      roam = TRUE,
      zoom = 1.05,
      layoutCenter = c('50%', '50%'),   
      layoutSize = "100%",
      emphasis = list(label = list(show = TRUE)),
      data = map_master_data[["2020"]]$density
    ),
    # 直方图柱状图
    list(
      id = "density_hist",
      type = "bar",
      barWidth = "75%",
      tooltip = list(show = FALSE),
      z = 10,           
      data = lapply(1:5, function(i) {
        list(value = init_counts[i], itemStyle = list(color = orrd_colors[i]))
      })
    )
  ),
  # 🎯 核心微调：将色块紧贴标题下方，并与底部的直方图之间拉开极好的和谐距离
  visualMap = list(
    type = "piecewise",
    splitNumber = 5,
    left = "22px",       # 【微调】配合 155px 的框宽水平居中
    top = "78px",        # 【已调好】色块从 55px 下调到 78px，刚好在标题下方展现，且离直方图有完美间距
    itemWidth = 14,
    itemHeight = 9,
    itemGap = 1.5,       
    inverse = FALSE,    
    z = 10,              
    textStyle = list(fontSize = 11, color = "#334155", fontFamily = "sans-serif"),
    pieces = list(
      list(min = global_min_density + step_len * 4, max = global_max_density, 
           label = paste0(round(global_min_density + step_len * 4), " +"), color = orrd_colors[5]),
      list(min = global_min_density + step_len * 3, max = global_min_density + step_len * 4, 
           label = paste0(round(global_min_density + step_len * 3), " - ", round(global_min_density + step_len * 4)), color = orrd_colors[4]),
      list(min = global_min_density + step_len * 2, max = global_min_density + step_len * 3, 
           label = paste0(round(global_min_density + step_len * 2), " - ", round(global_min_density + step_len * 3)), color = orrd_colors[3]),
      list(min = global_min_density + step_len, max = global_min_density + step_len * 2, 
           label = paste0(round(global_min_density + step_len), " - ", round(global_min_density + step_len * 2)), color = orrd_colors[2]),
      list(min = global_min_density, max = global_min_density + step_len, 
           label = paste0(round(global_min_density), " - ", round(global_min_density + step_len)), color = orrd_colors[1])
    )
  ),
  tooltip = list(
    trigger = "item",
    formatter = htmlwidgets::JS(paste0("
      function(params) {
        if(params.componentSubtype === 'bar') return ''; 
        var master = ", master_data_json, ";
        var currentYear = window.selected_seoul_year || '2020';
        var name = params.name;
        var density = params.value;
        var yearData = master[currentYear];
        var count = (yearData && yearData.count_lookup && yearData.count_lookup[name]) ? yearData.count_lookup[name] : '无数据';
        if (isNaN(density)) { density = '-'; }
        return '<b>' + name + ' (' + currentYear + '年)</b><br/>' +
               '老人密度: ' + density + ' 人/㎢<br/>' +
               '老人数量: ' + count + ' 人';
      }
    "))
  )
)

# ==============================================================================
# 5. 网页外挂注入 (【位置与大小百分之百原封不动】)
# ==============================================================================
# 5.1 右上角年份单选 (严格不动)
html_box <- htmltools::tags$div(
  style = "position: absolute; top: 55px; right: 15px; z-index: 999; 
           background: rgba(255, 255, 255, 0.85) !important; 
           backdrop-filter: blur(8px) !important; 
           -webkit-backdrop-filter: blur(8px) !important;
           padding: 6px 10px !important; 
           border-radius: 8px !important; 
           box-shadow: 0 4px 16px rgba(0, 0, 0, 0.06) !important; 
           border: 1px solid rgba(226, 232, 240, 0.8) !important; 
           font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif !important;
           width: auto !important; 
           max-width: 95px !important; 
           min-width: 0 !important;
           box-sizing: border-box !important;",
  
  htmltools::tags$style(htmltools::HTML("
    .mini-vertical-item {
      margin: 3px 0 !important;
      padding: 0 !important;
      display: flex !important; 
      flex-direction: row !important;  
      align-items: center !important; 
      cursor: pointer !important;
      width: 100% !important;
    }
    .mini-radio-dot {
      appearance: none !important;
      -webkit-appearance: none !important;
      width: 10px !important;    
      height: 10px !important;
      border: 1.5px solid #cbd5e1 !important;
      border-radius: 50% !important;
      outline: none !important;
      margin: 0 6px 0 0 !important;   
      padding: 0 !important;
      cursor: pointer !important;
      flex-shrink: 0 !important;         
      transition: all 0.15s ease-in-out;
    }
    .mini-radio-dot:checked {
      border-color: #f46d43 !important;
      background-color: #d73027 !important; 
      box-shadow: 0 0 0 2px rgba(244, 109, 67, 0.2) !important;
    }
    .mini-text-label {
      font-size: 11px !important;         
      font-weight: bold !important; 
      color: #475569 !important;
      cursor: pointer !important; 
      user-select: none !important; 
      white-space: nowrap !important;    
      margin: 0 !important;
      padding: 0 !important;
      line-height: 1.2 !important;
    }
    .mini-radio-dot:checked + .mini-text-label {
      color: #d73027 !important;         
    }
  ")),
  
  lapply(years_list, function(y) {
    htmltools::tags$label(
      `for` = paste0("radio_", y),
      class = "mini-vertical-item",
      htmltools::tags$input(
        type = "radio", 
        name = "year_select", 
        class = "mini-radio-dot",
        id = paste0("radio_", y),
        value = y,
        checked = if(y == 2020) "checked" else NULL
      ),
      htmltools::tags$span(
        class = "mini-text-label",
        paste0(y, "年")
      )
    )
  })
)

# 5.2 左上角精致外框 (【完全保留您原封不动的完美大小和位置】)
legend_border_box <- htmltools::tags$div(
  style = "position: absolute; top: 50px; left: 15px; width: 155px; height: 165px; 
           z-index: 1; 
           background: transparent !important; 
           border: 1px solid rgba(226, 232, 240, 0.9) !important; 
           border-radius: 8px !important; 
           box-shadow: 0 4px 16px rgba(0, 0, 0, 0.05), inset 0 0 0 20px rgba(255, 255, 255, 0.5) !important; 
           pointer-events: none !important; 
           padding: 6px 10px; box-sizing: border-box; display: flex; flex-direction: column; justify-content: flex-start;",
  
  htmltools::tags$div(
    style = "font-size: 11px !important; font-weight: bold !important; color: #1e293b !important;
             margin-bottom: 2px !important; font-family: sans-serif !important; z-index: 1000;",
    htmltools::HTML("老人密度 (人/环境)")
  )
)

# 5.3 组合渲染输出与联动脚本 (严格不动)
e_charts() %>% 
  e_map_register("Seoul", seoul_geojson) %>% 
  e_list(my_option) %>% 
  htmlwidgets::appendContent(html_box) %>% 
  htmlwidgets::appendContent(legend_border_box) %>% 
  htmlwidgets::onRender(paste0("
    function(el, x) {
      var chart = echarts.getInstanceByDom(el);
      var masterData = ", master_data_json, ";
      var colors = ['#fef0d9', '#fdcc8a', '#fc8d59', '#e34a33', '#b30000'];
      
      window.selected_seoul_year = '2020';
      
      document.querySelectorAll('input[name=\"year_select\"]').forEach(function(radio) {
        radio.addEventListener('change', function(e) {
          var targetYear = e.target.value;
          window.selected_seoul_year = targetYear;
          
          var newHistCounts = masterData[targetYear].hist_counts;
          var newBarData = [];
          for(var i=0; i<5; i++) {
            newBarData.push({
              value: newHistCounts[i],
              itemStyle: { color: colors[i] }
            });
          }
          
          chart.setOption({
            series: [
              { id: 'seoul_main_map', data: masterData[targetYear].density },
              { id: 'density_hist', data: newBarData }
            ]
          });
        });
      });
    }
  "))