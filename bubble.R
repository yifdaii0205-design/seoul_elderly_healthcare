
library(tidyverse)
library(echarts4r)
library(readxl)

# ==============================================================================
# 🟩 1. 数据高精度清洗
# ==============================================================================
data_path <- "D:/Study/AI_class/26.1lastpre/seoul_facility_data.xlsx"
raw_data <- read_xlsx(data_path)

# 🎨 6-class Pastel1 调色盘
pastel6_colors <- c("#fbb4ae", "#b3cde3", "#ccebc5", "#decbe4", "#fed9a6", "#ffffcc")

clean_data <- raw_data %>%
  set_names(c("year", "district", "total_population", "elderly_population", "facility_count")) %>%
  filter(!is.na(year)) %>%
  mutate(
    year = as.numeric(year),
    total_population = as.numeric(str_remove_all(total_population, "[, ]")),
    elderly_population = as.numeric(str_remove_all(elderly_population, "[, ]")),
    facility_count = as.numeric(str_remove_all(facility_count, "[, ]")),
    elderly_rate = round((elderly_population / total_population) * 100, 2)
  )

# 在 R 端根据行政区分配固定的 6 色索引
districts_vec <- unique(clean_data$district)
district_color_map <- tibble(
  district = districts_vec,
  color_assigned = pastel6_colors[(0:(length(districts_vec)-1) %% length(pastel6_colors)) + 1]
)

clean_data <- clean_data %>% left_join(district_color_map, by = "district")

years_vec <- sort(unique(clean_data$year))

# 组装纯净的多维数据包
json_data_list <- list()
yearly_slopes <- list() 

for(i in 1:length(years_vec)){
  current_year <- years_vec[i]
  year_df <- clean_data %>% filter(year == current_year)
  
  total_elderly_year <- sum(year_df$elderly_population, na.rm = TRUE)
  total_facility_year <- sum(year_df$facility_count, na.rm = TRUE)
  yearly_slopes[[as.character(current_year)]] <- total_facility_year / total_elderly_year
  
  year_series <- list()
  for(j in 1:length(districts_vec)){
    d_df <- year_df %>% filter(district == districts_vec[j])
    if(nrow(d_df) > 0){
      year_series[[districts_vec[j]]] <- list(
        coord = c(d_df$elderly_population, d_df$facility_count, d_df$elderly_rate),
        color = d_df$color_assigned
      )
    } else {
      year_series[[districts_vec[j]]] <- list(coord = c(0, 0, 0), color = "#fbb4ae")
    }
  }
  json_data_list[[as.character(current_year)]] <- year_series
}

# ==============================================================================
# 🟩 2. 纯净底座配置
# ==============================================================================
base_chart <- e_charts() %>%
  e_grid(left = "6%", right = "12%", top = "10%", bottom = "10%") %>%
  e_x_axis(
    name = "需求 (老人数/万名) ➡️", nameLocation = "middle", nameGap = 35,
    nameTextStyle = list(color = "#1E293B", fontSize = 12, fontWeight = "bold"), 
    min = 0, 
    max = max(clean_data$elderly_population) * 1.15,
    splitLine = list(show = FALSE), 
    axisLine = list(lineStyle = list(color = "#64748B")), 
    axisLabel = list(
      color = "#475569", fontSize = 11,
      formatter = htmlwidgets::JS("function(val) { return val / 10000; }") 
    )
  ) %>%
  e_y_axis(
    name = "⬆️ 供给 (养老设施数)", nameLocation = "end", nameGap = 15,
    nameTextStyle = list(color = "#1E293B", fontSize = 12, fontWeight = "bold"), 
    min = 0, max = 3000, 
    axisLine = list(lineStyle = list(color = "#64748B")),
    axisLabel = list(color = "#475569", fontSize = 11),  
    splitLine = list(show = FALSE) 
  ) %>%
  e_tooltip(
    trigger = "item",
    backgroundColor = "rgba(255, 255, 255, 0.98)", borderColor = "#CBD5E1",                     
    textStyle = list(color = "#1E293B"),          
    formatter = htmlwidgets::JS("function(p){ if(!p.value || p.value.length < 3) return ''; return '📍 <b>'+p.seriesName+'</b><br/>🧓 老年人口: '+p.value[0].toLocaleString()+' 名<br/>🏢 养老设施: '+p.value[1].toLocaleString()+' 个<br/>📈 老龄化率: '+p.value[2]+' %';}")
  ) %>%
  e_legend(show = FALSE)

# 按区安全创建虚空序列
for(d in districts_vec){
  base_chart <- base_chart %>% e_scatter(facility_count, name = d, symbolSize = 25)
}

base_chart$x$customTimelineData <- json_data_list
base_chart$x$customYears <- years_vec
base_chart$x$customDistricts <- districts_vec
base_chart$x$yearlySlopes <- yearly_slopes 

# ==============================================================================
# 🟩 3. JS 原生引擎
# ==============================================================================
final_chart <- htmlwidgets::onRender(base_chart, "
function(el, x) {
  el.style.backgroundColor = '#FFFFFF'; 
  var chart = echarts.getInstanceByDom(el);
  var years = x.customYears;
  var districts = x.customDistricts;
  var fullData = x.customTimelineData;
  var slopesMap = x.yearlySlopes; 
  
  var xMaxVal = chart.getOption().xAxis[0].max || 120000;
  var options_array = [];
  
  for(var i=0; i<years.length; i++) {
    var year_str = years[i].toString();
    var currentSlope = slopesMap[year_str]; 
    var yLineTarget = xMaxVal * currentSlope;
    
    var series_config = [];
    for(var j=0; j<districts.length; j++) {
      var name = districts[j];
      var dataObj = fullData[year_str][name] || {coord: [0,0,0], color: '#fbb4ae'};
      
      var base_series = {
        name: name,
        data: [dataObj.coord],
        type: 'scatter',
        itemStyle: { 
          color: dataObj.color, 
          opacity: 0.88,
          shadowBlur: 5,
          shadowColor: 'rgba(0, 0, 0, 0.15)'
        },
        symbolSize: function(val) { 
          var rate = val[2]; 
          return Math.max(38, Math.pow(rate, 2.7) * 0.019); 
        },
        // 🎯【修改这里】：将 show 改为 false，气泡上就没有任何名字了
        label: {
          show: false
        }
      };
      
      if (j === 0) {
        base_series.markLine = {
          silent: true,
          symbol: ['none', 'none'],
          lineStyle: { color: 'rgba(71, 85, 105, 0.45)', type: 'dashed', width: 1.5 },
          data: [[{ coord: [0, 0] }, { coord: [xMaxVal, yLineTarget] }]]
        };
      }
      series_config.push(base_series);
    }
    options_array.push({ series: series_config });
  }
  
  chart.setOption({
    timeline: {
      data: years.map(String),
      axisType: 'category', orient: 'vertical', inverse: true, autoPlay: false, playInterval: 2500,
      right: '-10px', top: '10%', bottom: '10%', width: '45',
      lineStyle: { color: 'rgba(0, 0, 0, 0.08)', width: 2 }, 
      label: { color: '#475569', fontSize: 11, position: 'left', formatter: function(v) { return v + ' '; } },
      checkpointStyle: { color: '#1890ff', borderWidth: 2, borderColor: '#FFFFFF', symbolSize: 10 },
      controlStyle: { show: true, itemSize: 18, color: '#475569', borderColor: '#475569' }
    },
    options: options_array
  });
  
  setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 200);
}
")

final_chart