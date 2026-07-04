# ==============================================================================
# 서울시 따릉이 수요 - 인자분석 시각화 (원본 코드 그대로, ML1-ML2 / ML3-ML4만 저장)
# 원본 파일: 다변량_층화_적용한_시각화코드.R
# 스타일/사이즈/레전드 위치 등 전부 원본 그대로 유지, setwd만 절대경로로 지정
# ==============================================================================

setwd('/Users/choiinjoon/git 정리/26seoulbike')

# 결과 이미지 저장 경로 (필요하면 이 부분만 수정하세요)
output_dir <- "/Users/choiinjoon/git 정리/26seoulbike/figures"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# ==============================================================================
# Factor Analysis + 연도별 count 4분위 시각화
# - 분석 기간: 2016-01-01 ~ 2024-12-31
# - count 분위는 전체 기간 기준이 아니라, 연도별로 따로 계산
# ==============================================================================

# install.packages("showtext")
# install.packages("ggrepel")
# install.packages("patchwork")

library(showtext)
library(ggplot2)
library(dplyr)
library(psych)
library(ggrepel)
library(patchwork)
library(lubridate)

# ------------------------------------------------------------------------------
# 0. 한글 폰트 설정
# ------------------------------------------------------------------------------

font_add(
  family = "AppleGothic",
  regular = "/System/Library/Fonts/Supplemental/AppleGothic.ttf"
)
showtext_auto()

# ------------------------------------------------------------------------------
# 1. 데이터 불러오기 + 분석 기간 제한
# ------------------------------------------------------------------------------

df_daily_air_clean <- read.csv("data/Seoul_bicycle_daily_air_clean.csv")

df_daily_air_clean <- df_daily_air_clean %>%
  mutate(
    date = as.Date(date),
    year = year(date)
  ) %>%
  filter(
    date >= as.Date("2016-01-01"),
    date <= as.Date("2024-12-31")
  )

head(df_daily_air_clean)
dim(df_daily_air_clean)
range(df_daily_air_clean$date)

# ------------------------------------------------------------------------------
# 2. 인자분석에 사용할 변수 선택
# ------------------------------------------------------------------------------

fa_cols <- c(
  "temperature", "precipitation", "windspeed", "humidity",
  "dew_point", "sunshine", "solar_radiation", "snowfall",
  "cloud_cover", "visibility", "ground_temp",
  "PM10", "PM25"
)

fa_data <- df_daily_air_clean %>%
  dplyr::select(dplyr::all_of(fa_cols))

# 결측 확인
dim(fa_data)
colSums(is.na(fa_data))

# ------------------------------------------------------------------------------
# 3. KMO, Bartlett 검정, 고유값 확인
# ------------------------------------------------------------------------------

R <- cor(fa_data)

KMO(R)

cortest.bartlett(R, n = nrow(fa_data))

eigen(R)$values

# ------------------------------------------------------------------------------
# 4. 인자분석: 상관행렬 기반 결과 확인
# ------------------------------------------------------------------------------

fa_result_2 <- fa(
  r = R,
  nfactors = 4,
  rotate = "varimax",
  fm = "ml",
  n.obs = nrow(fa_data)
)

print(fa_result_2)#, cut = 0.3)
fa_result_2$loadings
fa_result_2$Vaccounted

# ------------------------------------------------------------------------------
# 5. 인자점수 계산용 인자분석
#    - 상관행렬 R로 돌리면 scores가 없을 수 있으므로 원자료 fa_data 사용
# ------------------------------------------------------------------------------

fa_result <- fa(
  r = fa_data,
  nfactors = 4,
  rotate = "varimax",
  fm = "ml",
  scores = "regression"
)

print(fa_result, cut = 0.7)

# ------------------------------------------------------------------------------
# 6. 인자점수 + count 연도별 4분위 결합
# ------------------------------------------------------------------------------

factor_scores <- as.data.frame(fa_result$scores)
colnames(factor_scores) <- c("ML1", "ML2", "ML3", "ML4")

fa_plot_data <- df_daily_air_clean %>%
  dplyr::select(date, year, count) %>%
  bind_cols(factor_scores) %>%
  group_by(year) %>%
  mutate(
    demand_group_num = ntile(count, 4)
  ) %>%
  ungroup() %>%
  mutate(
    demand_group = factor(
      demand_group_num,
      levels = c(1, 2, 3, 4),
      labels = c(
        "1분위: 수요 매우 적음",
        "2분위: 수요 적음",
        "3분위: 수요 많음",
        "4분위: 수요 매우 많음"
      )
    )
  )

# 연도별로 분위가 잘 나뉘었는지 확인
fa_plot_data %>%
  count(year, demand_group)

# ------------------------------------------------------------------------------
# 7. 색상, 변수명, 축 이름 설정
# ------------------------------------------------------------------------------

demand_colors <- c(
  "1분위: 수요 매우 적음" = "#2166AC",
  "2분위: 수요 적음"      = "#67A9CF",
  "3분위: 수요 많음"      = "#F4A582",
  "4분위: 수요 매우 많음" = "#B2182B"
)

kor_names <- c(
  temperature     = "기온",
  precipitation   = "강수량",
  windspeed       = "풍속",
  humidity        = "습도",
  dew_point       = "이슬점",
  sunshine        = "일조시간",
  solar_radiation = "일사량",
  snowfall        = "적설량",
  cloud_cover     = "운량",
  visibility      = "가시거리",
  ground_temp     = "지면온도",
  PM10            = "미세먼지",
  PM25            = "초미세먼지"
)

factor_labels <- c(
  ML1 = "ML1: 온도·열환경 요인",
  ML2 = "ML2: 맑음·일사 요인",
  ML3 = "ML3: 대기질 요인",
  ML4 = "ML4: 습도 요인"
)

loading_all <- as.data.frame(unclass(fa_result$loadings)) %>%
  tibble::rownames_to_column("variable") %>%
  mutate(variable_kor = kor_names[variable])

# ------------------------------------------------------------------------------
# 8. 공통 theme 함수
# ------------------------------------------------------------------------------

make_inner_legend_theme <- function() {
  theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 13),
      axis.title = element_text(size = 11),
      axis.text = element_text(size = 9),
      
      # 레전드 내부 좌상단
      legend.position = c(0.03, 0.93),
      legend.justification = c(0, 1),
      legend.direction = "vertical",
      
      legend.title = element_text(size = 7),
      legend.text = element_text(size = 6.5),
      legend.key.size = unit(0.25, "cm"),
      legend.spacing.y = unit(0.01, "cm"),
      legend.spacing.x = unit(0.01, "cm"),
      legend.margin = margin(2, 2, 2, 2),
      
      legend.background = element_rect(
        fill = scales::alpha("white", 0.75),
        color = "gray70",
        linewidth = 0.25
      ),
      
      plot.margin = margin(8, 8, 8, 8)
    )
}

# ------------------------------------------------------------------------------
# 9. 1x2 인자점수 시각화 함수
#    왼쪽: 산점도 + loading vector
#    오른쪽: 채워진 타원 + 중심 이동 방향
#    loading은 해당 두 축 중 하나라도 |loading| >= 0.7인 변수만 표시
# ------------------------------------------------------------------------------

#make_factor_pair_plot <- function(x_factor, y_factor,
#                                  loading_cut = 0.7,
#                                  arrow_scale = 2.7,
#                                  ellipse_level = 0.68,
#                                  legend_pos = c(0.03, 0.93)) {

make_factor_pair_plot <- function(x_factor, y_factor,
                                  loading_cut = 0.7,
                                  arrow_scale = 2.7,
                                  ellipse_level = 0.68,
                                  legend_pos = c(0.60, 0.24)) {
  
  # loading 벡터 준비
  loading_pair <- loading_all %>%
    dplyr::select(variable, variable_kor, all_of(x_factor), all_of(y_factor)) %>%
    rename(
      x_loading = all_of(x_factor),
      y_loading = all_of(y_factor)
    ) %>%
    filter(abs(x_loading) >= loading_cut | abs(y_loading) >= loading_cut) %>%
    mutate(
      x_arrow = x_loading * arrow_scale,
      y_arrow = y_loading * arrow_scale
    )
  
  # 수요 분위별 중심점
  # 여기서 demand_group_num은 이미 연도별 4분위 기준으로 만들어진 값
  centroid_pair <- fa_plot_data %>%
    group_by(demand_group_num, demand_group) %>%
    summarise(
      x = mean(.data[[x_factor]], na.rm = TRUE),
      y = mean(.data[[y_factor]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(demand_group_num)
  
  # 공통 축 범위
  xlim_pair <- range(c(fa_plot_data[[x_factor]], loading_pair$x_arrow), na.rm = TRUE)
  ylim_pair <- range(c(fa_plot_data[[y_factor]], loading_pair$y_arrow), na.rm = TRUE)
  
  xpad <- diff(xlim_pair) * 0.06
  ypad <- diff(ylim_pair) * 0.06
  
  xlim_pair <- c(xlim_pair[1] - xpad, xlim_pair[2] + xpad)
  ylim_pair <- c(ylim_pair[1] - ypad, ylim_pair[2] + ypad)
  
  common_theme <- make_inner_legend_theme() +
    theme(
      legend.position = legend_pos
    )
  
  # --------------------------------------------------------------------------
  # 왼쪽: 산점도 + loading vector
  # --------------------------------------------------------------------------
  
  p_scatter_loading <- ggplot() +
    geom_point(
      data = fa_plot_data,
      aes(
        x = .data[[x_factor]],
        y = .data[[y_factor]],
        color = demand_group
      ),
      alpha = 1,
      size = 1.45
    ) +
    geom_segment(
      data = loading_pair,
      aes(
        x = 0,
        y = 0,
        xend = x_arrow,
        yend = y_arrow
      ),
      arrow = arrow(length = unit(0.28, "cm")),
      color = "black",
      linewidth = 1.15
    ) +
    geom_label_repel(
      data = loading_pair,
      aes(
        x = x_arrow,
        y = y_arrow,
        label = variable_kor
      ),
      color = "white",
      fill = "black",
      size = 3.5,
      label.size = 0.15,
      label.padding = unit(0.15, "lines"),
      max.overlaps = 30
    ) +
    scale_color_manual(
      values = demand_colors,
      name = "연도별 일별 대여량 분위"
    ) +
    guides(
      color = guide_legend(
        ncol = 1,
        override.aes = list(size = 2.4, alpha = 1)
      )
    ) +
    coord_cartesian(xlim = xlim_pair, ylim = ylim_pair) +
    labs(
      title = paste0(x_factor, "-", y_factor, " 인자점수와 인자적재 벡터"),
      x = factor_labels[x_factor],
      y = factor_labels[y_factor]
    ) +
    common_theme
  
  # --------------------------------------------------------------------------
  # 오른쪽: 타원 + 중심 이동 방향
  # --------------------------------------------------------------------------
  
  p_ellipse <- ggplot(
    fa_plot_data,
    aes(
      x = .data[[x_factor]],
      y = .data[[y_factor]]
    )
  ) +
    stat_ellipse(
      aes(
        fill = demand_group,
        color = demand_group
      ),
      geom = "polygon",
      type = "norm",
      level = ellipse_level,
      alpha = 0.20,
      linewidth = 0.85
    ) +
    geom_path(
      data = centroid_pair,
      aes(
        x = x,
        y = y,
        group = 1
      ),
      inherit.aes = FALSE,
      color = "black",
      linewidth = 1.15,
      arrow = arrow(length = unit(0.28, "cm"))
    ) +
    geom_point(
      data = centroid_pair,
      aes(x = x, y = y),
      inherit.aes = FALSE,
      color = "black",
      size = 3.1
    ) +
    geom_text(
      data = centroid_pair,
      aes(
        x = x,
        y = y,
        label = demand_group_num
      ),
      inherit.aes = FALSE,
      color = "white",
      size = 2.8
    ) +
    scale_color_manual(
      values = demand_colors,
      name = "연도별 일별 대여량 분위"
    ) +
    scale_fill_manual(
      values = demand_colors,
      name = "연도별 일별 대여량 분위"
    ) +
    guides(
      color = guide_legend(
        ncol = 1,
        override.aes = list(size = 2.4, alpha = 1)
      ),
      fill = "none"
    ) +
    coord_cartesian(xlim = xlim_pair, ylim = ylim_pair) +
    labs(
      title = paste0(x_factor, "-", y_factor, " 수요 분위별 분포 영역"),
      x = factor_labels[x_factor],
      y = factor_labels[y_factor]
    ) +
    common_theme
  
  # --------------------------------------------------------------------------
  # 1 x 2 결합
  # --------------------------------------------------------------------------
  
  p_scatter_loading + p_ellipse +
    plot_layout(ncol = 2, guides = "keep")
}

# ------------------------------------------------------------------------------
# 10. 그래프 생성 (요청하신 ML1-ML2, ML3-ML4 두 개만)
# ------------------------------------------------------------------------------

plot_ML1_ML2 <- make_factor_pair_plot("ML1", "ML2")
plot_ML3_ML4 <- make_factor_pair_plot("ML3", "ML4")

plot_ML1_ML2
plot_ML3_ML4

# ------------------------------------------------------------------------------
# 11. 저장 (절대경로)
# ------------------------------------------------------------------------------

ggsave(
  filename = file.path(output_dir, "factor_ML1_ML2.png"),
  plot = plot_ML1_ML2,
  width = 10,
  height = 5,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = file.path(output_dir, "factor_ML3_ML4.png"),
  plot = plot_ML3_ML4,
  width = 10,
  height = 5,
  dpi = 300,
  bg = "white"
)

