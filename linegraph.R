
# ==============================================================================
# 🟩 1. 导入包与数据聚合
# ==============================================================================
library(tidyverse)
library(readxl)
library(echarts4r)

# 📊 1) 人口数据 (2020-2025)
df_pop_raw <- read_excel("D:/Study/AI_class/26.1lastpre/seoul_population.xlsx")
df_pop_summary <- df_pop_raw %>%
  group_by(year) %>%
  summarise(
    seoul_elderly_total = sum(elderly_population, na.rm = TRUE) / 100000, # 单位：十万名
    seoul_aging_rate    = (sum(elderly_population, na.rm = TRUE) / sum(total_population, na.rm = TRUE)) * 100
  ) %>%
  ungroup()

# 🏢 2) 设施数据 (2020-2024)
df_fac_raw <- read_excel("D:/Study/AI_class/26.1lastpre/seoul_facility_data.xlsx")
df_fac_summary <- df_fac_raw %>%
  group_by(year) %>%
  summarise(
    seoul_facility_total  = sum(facility_count, na.rm = TRUE),
    seoul_elderly_for_fac = sum(elderly_population, na.rm = TRUE),
    seoul_deficit_score   = seoul_elderly_for_fac / seoul_facility_total
  ) %>%
  ungroup() %>%
  filter(year <= 2024)


# ==============================================================================
# 🟩 2. 提取原生 ECharts 显式数组
# ==============================================================================
years_pop     <- as.character(df_pop_summary$year)
elderly_total <- round(df_pop_summary$seoul_elderly_total, 2)
aging_rate    <- round(df_pop_summary$seoul_aging_rate, 2)

years_fac      <- as.character(df_fac_summary$year)
facility_total <- df_fac_summary$seoul_facility_total
deficit_score  <- round(df_fac_summary$seoul_deficit_score, 2)


# ==============================================================================
# 🟩 3. 配置双网格大屏（精准对齐原有样式，仅翻转背景与文本色彩）
# ==============================================================================
native_option <- list(
  # 📋 小标题居中（颜色由白改为深色 #1E293B）
  title = list(
    list(
      text = "首尔市老年人口及老龄化率变化趋势 (2020-2025)",
      left = "center",
      top = "2%", 
      textStyle = list(color = "#1E293B", fontSize = 14, fontWeight = "bold")
    ),
    list(
      text = "首尔市福利设施数量与资源赤字演变趋势 (2020-2024)",
      left = "center",
      top = "54%", 
      textStyle = list(color = "#1E293B", fontSize = 14, fontWeight = "bold")
    )
  ),
  # 📋 悬停提示框改为符合白底的亮色轻量级面板
  tooltip = list(
    trigger = "axis",
    axisPointer = list(
      type = "line", 
      lineStyle = list(color = "rgba(100,116,139,0.6)", width = 1, type = "dashed")
    ),
    formatter = htmlwidgets::JS("
      function (params) {
        let res = '<span style=\"color:#1E293B; font-weight:bold;\">' + params[0].name + '</span><br/>';
        params.forEach(function (item) {
          let value = item.value;
          if (value === null || value === undefined) {
            value = '-';
          } else {
            if (item.seriesName.includes('老龄化率')) {
              value += '%';
            } else if (item.seriesName.includes('赤字')) {
              value = parseFloat(value).toFixed(2);
            } else if (item.seriesName.includes('人口总数')) {
              value = parseFloat(value).toFixed(2);
            }
          }
          
          // 🪄 核心魔术克隆：提取真实的边框颜色 (item.borderColor)，保持原有的圆圈颜色纠正机制
          let trueColor = item.borderColor || item.color;
          let correctedMarker = item.marker.replace(/background-color:[^;'\"]+/g, 'background-color:' + trueColor);
          
          res += '<span style=\"color:#475569;\">' + correctedMarker + item.seriesName + ': <b>' + value + '</b></span><br/>';
        });
        return res;
      }
    "),
    backgroundColor = "rgba(255, 255, 255, 0.95)", 
    borderColor = "#E2E8F0",
    borderWidth = 1,
    textStyle = list(size = 12, color = "#1E293B")
  ),
  # 📐 间距和高度保持原有黄金比例不变
  grid = list(
    list(top = "12%", height = "28%", left = "10%", right = "10%"), 
    list(top = "64%", height = "28%", left = "10%", right = "10%")  
  ),
  xAxis = list(
    list(type = "category", gridIndex = 0, data = years_pop, boundaryGap = TRUE, 
         axisLine = list(lineStyle = list(color = "#64748B")), axisLabel = list(color = "#475569")),
    list(type = "category", gridIndex = 1, data = years_fac, boundaryGap = TRUE, 
         axisLine = list(lineStyle = list(color = "#64748B")), axisLabel = list(color = "#475569"))
  ),
  yAxis = list(
    # --- 图 1 (上) Y 轴 ---
    list(type = "value", scale = TRUE, gridIndex = 0, name = "人口数 (十万名)", 
         nameTextStyle = list(color = "#475569"), axisLabel = list(color = "#475569"),
         axisLine = list(show = FALSE), # 保持不画纵向主轴线
         splitLine = list(lineStyle = list(color = "rgba(0,0,0,0.12)"))), # 横向刻度线转为清晰可见的浅灰细线
    list(type = "value", scale = TRUE, gridIndex = 0, name = "老龄化率 (%)", position = "right", 
         nameTextStyle = list(color = "#475569"), axisLabel = list(formatter = "{value}%", color = "#475569"), 
         axisLine = list(show = FALSE), 
         splitLine = list(show = FALSE)),
    # --- 图 2 (下) Y 轴 ---
    list(type = "value", scale = TRUE, gridIndex = 1, name = "设施数量 (个)", 
         nameTextStyle = list(color = "#475569"), axisLabel = list(color = "#475569"),
         axisLine = list(show = FALSE), 
         splitLine = list(lineStyle = list(color = "rgba(0,0,0,0.12)"))),
    list(type = "value", scale = TRUE, gridIndex = 1, name = "资源赤字 (人/个)", position = "right", 
         nameTextStyle = list(color = "#475569"), axisLabel = list(color = "#475569"),
         axisLine = list(show = FALSE), 
         splitLine = list(show = FALSE))
  ),
  # 🎨 完美的空心参数配置（仅将空心背景从 `#222a35` 替换为白色的 `#FFFFFF`）
  series = list(
    # --- 上半场线条 ---
    list(
      name = "老年人口总数", type = "line", xAxisIndex = 0, yAxisIndex = 0, data = elderly_total, smooth = TRUE, 
      symbol = "circle", symbolSize = 7,
      lineStyle = list(color = "#FAC858", width = 2), 
      itemStyle = list(
        color = "#FFFFFF",                  # 💡 按钮内部空心改为纯白底色
        borderColor = "#FAC858",           # 外圈线框维持原色
        borderWidth = 2
      )
    ),
    list(
      name = "老龄化率", type = "line", xAxisIndex = 0, yAxisIndex = 1, data = aging_rate, smooth = TRUE, 
      symbol = "circle", symbolSize = 7,
      lineStyle = list(color = "#EE6666", width = 2),
      itemStyle = list(
        color = "#FFFFFF",                  # 💡 按钮内部空心改为纯白底色
        borderColor = "#EE6666", 
        borderWidth = 2
      )
    ),
    
    # --- 下半场线条 ---
    list(
      name = "设施数量", type = "line", xAxisIndex = 1, yAxisIndex = 2, data = facility_total, smooth = TRUE, 
      symbol = "circle", symbolSize = 7,
      lineStyle = list(color = "#5470C6", width = 2),
      itemStyle = list(
        color = "#FFFFFF",                  # 💡 按钮内部空心改为纯白底色
        borderColor = "#5470C6", 
        borderWidth = 2
      )
    ),
    list(
      name = "资源赤字得分", type = "line", xAxisIndex = 1, yAxisIndex = 3, data = deficit_score, smooth = TRUE, 
      symbol = "circle", symbolSize = 7,
      lineStyle = list(color = "#91CC75", width = 2),
      itemStyle = list(
        color = "#FFFFFF",                  # 💡 按钮内部空心改为纯白底色
        borderColor = "#91CC75", 
        borderWidth = 2
      )
    )
  )
)

# ==============================================================================
# 🟩 4. 渲染输出（移除暗黑主题，优雅回归标准亮白画布）
# ==============================================================================
e_charts() %>% 
  e_list(native_option)
