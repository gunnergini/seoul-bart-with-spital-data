##### Seoul Housing Price Prediction with BAMDT ######
##### 서울 주택 가격 예측 - BAMDT 모델 ######

rm(list=ls())
# 'G:/'와 같은 절대 경로는 다른 컴퓨터에서 오류를 발생시킬 수 있습니다.
# function.R, smdt.R, bart.R 파일들을 현재 작업 중인 seoul_claude.R 파일과
# 같은 폴더에 위치시킨 후, 아래와 같이 파일 이름만으로 호출하는 것이 좋습니다.
# RStudio에서 실행하는 경우, 자동으로 스크립트 파일이 있는 위치를 작업 디렉토리로 설정해줍니다.
source('function.R')
source('smdt.R')
source('bart.R')

### Get model inputs -----

# 경계 데이터 및 도로 장애물 불러오기
library(osmdata)
library(sf)
library(ggplot2)

# ============================================================
# 1. 서울특별시 행정 경계 불러오기
# ============================================================
# admin_level=4: 한국의 특별시/광역시/도 단위
seoul <- opq(bbox = "Seoul, South Korea") |>
  add_osm_feature(key = "boundary", value = "administrative") |>
  add_osm_feature(key = "name", value = "서울특별시") |>
  add_osm_feature(key = "admin_level", value = "4") |>
  osmdata_sf()
seoul <- seoul$osm_multipolygons[which.max(st_area(seoul$osm_multipolygons)), ]

# CRS 통일 (WGS84)
seoul <- st_transform(seoul, 4326)

# 외곽선(경계)만 추출
polys <- st_cast(seoul, "POLYGON")
outer_rings <- lapply(st_geometry(polys), function(x) {
  st_polygon(list(x[[1]]))
})
seoul_boundary <- st_sfc(outer_rings, crs = 4326) %>% st_union()

# ============================================================
# 2. 도로 장애물 (Barriers) 불러오기
# ============================================================

# 서울 주요 도로 한 번에 불러오기 (단일 쿼리)
# motorway, trunk 등급 도로 수집
# ---------------------------------------------------------------
cat("\n=== 서울 주요 도로 일괄 수집 ===\n")

seoul_major_roads <- opq(bbox = "Seoul, South Korea", timeout = 180) %>%
  add_osm_feature(
    key = "highway",
    value = c("motorway", "trunk")
  ) %>%
  osmdata_sf()

# osm_lines + osm_multilines 합치기
all_roads <- NULL
if (!is.null(seoul_major_roads$osm_lines) && nrow(seoul_major_roads$osm_lines) > 0) {
  all_roads <- seoul_major_roads$osm_lines
}
if (!is.null(seoul_major_roads$osm_multilines) && nrow(seoul_major_roads$osm_multilines) > 0) {
  ml <- st_cast(seoul_major_roads$osm_multilines, "LINESTRING")
  if (is.null(all_roads)) {
    all_roads <- ml
  } else {
    # 공통 컬럼만 맞춰서 합치기
    common_cols <- intersect(names(all_roads), names(ml))
    all_roads <- rbind(all_roads[, common_cols], ml[, common_cols])
  }
}

cat(sprintf("전체 수집된 도로 세그먼트: %d개\n", nrow(all_roads)))

# 수집된 도로 이름 확인 (디버깅용)
if ("name" %in% names(all_roads)) {
  road_names_in_data <- unique(all_roads$name)
  cat(sprintf("고유 도로 이름 수: %d개\n", length(road_names_in_data)))
}

# 경계 + 도로 + 데이터 포인트 시각화
ggplot() +
  geom_sf(data = seoul_boundary, fill = NA, color = "black", linewidth = 1) +
  geom_point(aes(x = lng, y = lat, color = avg_sales), data = dt, size = 0.8) +
  scale_color_gradientn(colors = rainbow(5),
                        labels = scales::comma) +
  labs(title = "데이터 전체",
       x = "Longitude", y = "Latitude",
       color = "평균매매가\n(만원)") +
  theme_minimal()

# ---------------------------------------------------------------
# 장애물로 사용할 6개 도로 필터링 (이름으로 grep)
# ---------------------------------------------------------------
target_patterns <- c(
  "동부간선"   = "동부간선",
  "서부간선"   = "서부간선",
  "경부고속"   = "경부고속",
  "내부순환"   = "내부순환",
  "북부간선"   = "북부간선",
  "분당수서" = "분당수서"
)

cat("\n=== 대상 도로 필터링 ===\n")
road_list <- list()

for (label in names(target_patterns)) {
  pattern <- target_patterns[[label]]
  
  # name 컬럼에서 패턴 매칭
  if ("name" %in% names(all_roads)) {
    idx <- grep(pattern, all_roads$name)
  } else {
    idx <- integer(0)
  }
  
  if (length(idx) > 0) {
    road_list[[label]] <- all_roads[idx, "geometry"]
    matched_names <- unique(all_roads$name[idx])
    cat(sprintf("  ✓ %s: %d세그먼트 (매칭: %s)\n",
                label, length(idx), paste(matched_names, collapse = ", ")))
  } else {
    cat(sprintf("  ✗ %s: 매칭 없음\n", label))
  }
}

cat(sprintf("\n총 %d/%d개 도로 필터링 완료\n",
            length(road_list), length(target_patterns)))

# 필터링된 도로 합치기
if (length(road_list) > 0) {
  roads_combined <- do.call(rbind, road_list)
  roads_combined <- st_transform(roads_combined, 4326)
} else {
  # 필터링 실패 시 전체 주요 도로를 장애물로 사용 (fallback)
  cat("⚠ 이름 매칭 실패 → 전체 주요 도로를 장애물로 사용합니다\n")
  roads_combined <- st_transform(all_roads[, "geometry"], 4326)
}

# 서울 경계 안으로 클리핑
roads_clipped <- st_intersection(roads_combined, seoul_boundary)

# 하나의 MULTILINESTRING으로 합치기
roads_merged <- roads_clipped %>%
  st_union() %>%
  st_line_merge()

cat(sprintf("최종 장애물 도로: %d세그먼트\n", length(st_geometry(roads_clipped))))

# ============================================================
# 3. 시각화 - 경계 + 도로 장애물
# ============================================================
ggplot() +
  geom_sf(data = seoul_boundary, fill = NA, color = "black", linewidth = 1) +
  geom_sf(data = roads_merged, aes(color = "도로 장애물"), linewidth = 0.6) +
  scale_color_manual(values = c("도로 장애물" = "red")) +
  labs(title = "서울특별시 경계 + 도로 장애물 (Barriers)",
       color = "") +
  theme_minimal()

# ============================================================
# 4. 데이터 준비 (seoul.csv)
# ============================================================
dt_raw <- read.csv("G:/seoul2.csv")

cat(sprintf("\n원본 데이터: %d건\n", nrow(dt_raw)))
cat(sprintf("좌표 범위: lat [%.4f, %.4f], lng [%.4f, %.4f]\n",
            min(dt_raw$lat), max(dt_raw$lat),
            min(dt_raw$lng), max(dt_raw$lng)))

# 건축연도 → 건축연수(age) 변환 (YYYYMM → 연 단위)
current_year <- as.numeric(format(Sys.Date(), "%Y"))
dt_raw$build_year <- as.numeric(substr(as.character(dt_raw$buildDate), 1, 4))
dt_raw$building_age <- current_year - dt_raw$build_year

# 공간 객체로 변환
pts_sf <- st_as_sf(dt_raw, coords = c("lng", "lat"), crs = 4326)

# 서울 경계 안에 있는 점만 필터링
inside <- st_intersects(pts_sf, seoul_boundary, sparse = FALSE)[, 1]
dt <- dt_raw[inside, ]
cat(sprintf("서울 경계 내 데이터: %d건\n", nrow(dt)))

# 결측치 제거
dt <- dt[complete.cases(dt[, c("lng", "lat", "avg_sales", "m2", "households", "score")]), ]
cat(sprintf("결측치 제거 후: %d건\n", nrow(dt)))

# 좌표, 반응변수, 설명변수 설정
coords <- as.matrix(dt[, c("lng", "lat")])
colnames(coords) <- c("lon", "lat")
n <- nrow(coords)

# Y: 평균 매매가 (avg_sales)
Y <- dt$avg_sales

# X: 설명변수 (m2: 면적, households: 세대수, score: 단지 점수)
# NOTE: building_age, p(평수) 등 추가 가능
X <- as.matrix(dt[, c("m2", "households", "p", "buildDate")])
p <- ncol(X)

cat(sprintf("\n최종 데이터: n=%d, p=%d\n", n, p))
cat(sprintf("Y (avg_sales) 범위: [%.0f, %.0f], 중앙값: %.0f\n",
            min(Y), max(Y), median(Y)))

# 경계 + 도로 + 데이터 포인트 시각화
ggplot() +
  geom_sf(data = seoul_boundary, fill = NA, color = "black", linewidth = 1) +
  geom_sf(data = roads_clipped, color = "red", linewidth = 0.5, alpha = 0.6) +
  geom_point(aes(x = lng, y = lat, color = avg_sales), data = dt, size = 0.8) +
  scale_color_gradientn(colors = rainbow(5),
                        labels = scales::comma) +
  labs(title = "서울 경계 + 도로 장애물 + 아파트 매매가",
       x = "Longitude", y = "Latitude",
       color = "평균매매가\n(만원)") +
  theme_minimal()

# ============================================================
# 5. 데이터 분할 (Train/Test)
# ============================================================
set.seed(2026)
library(caret)
train_idx <- createDataPartition(dt$avg_sales, p = 0.8, list = FALSE)

# 훈련 데이터
dt_train <- dt[train_idx, ]
coordstrain <- as.matrix(dt_train[, c("lng", "lat")])
Xtrain <- as.matrix(dt_train[, c("m2", "households", "p", "buildDate")])
Ytrain <- dt_train$avg_sales
ntrain <- nrow(coordstrain)
ptrain <- ncol(X)

# 테스트 데이터
dt_test <- dt[-train_idx, ]
coords_test <- as.matrix(dt_test[, c("lng", "lat")])
X_test <- as.matrix(dt_test[, c("m2", "households", "p", "buildDate")])
Y_test <- dt_test$avg_sales
n_test <- nrow(coords_test)

cat(sprintf("Train: %d건, Test: %d건\n", ntrain, n_test))

# ============================================================
# 6. ubnd 생성 (경계 + 도로 장애물 세그먼트)
# ============================================================
# 핵심: OSM 경계는 수천 개 점 → st_simplify로 단순화
# dTolerance: 단순화 허용 오차 (도 단위, ~0.001도 ≈ 100m)
boundary_simple <- st_simplify(seoul_boundary, dTolerance = 0.001)
roads_simple    <- st_simplify(roads_merged, dTolerance = 0.001)

cat("\n단순화 전후 비교:\n")
cat(sprintf("  외곽 경계: %d → %d 점\n",
            nrow(st_coordinates(seoul_boundary)),
            nrow(st_coordinates(boundary_simple))))
cat(sprintf("  도로:      %d → %d 점\n",
            nrow(st_coordinates(roads_merged)),
            nrow(st_coordinates(roads_simple))))

# 외곽 경계 좌표 추출
outer_coords_raw <- st_coordinates(boundary_simple)
outer_xy <- outer_coords_raw[, c("X", "Y")]
if (!isTRUE(all.equal(outer_xy[1, ], outer_xy[nrow(outer_xy), ],
                      check.attributes = FALSE))) {
  outer_xy <- rbind(outer_xy, outer_xy[1, ])
}

# 도로 좌표 추출
road_coords_raw <- st_coordinates(roads_simple)
road_xy <- road_coords_raw[, c("X", "Y")]

# 세그먼트 생성 - 외곽 경계
n_outer <- nrow(outer_xy)
outer_segments <- cbind(
  outer_xy[-n_outer, 1], outer_xy[-n_outer, 2],
  outer_xy[-1, 1],       outer_xy[-1, 2]
)

# 세그먼트 생성 - 도로 장애물
# 도로는 여러 개의 LINESTRING으로 구성될 수 있음
# 각 LINESTRING 내에서만 연속 세그먼트 생성 (다른 line 간 연결 방지)
road_geom <- st_geometry(roads_simple)

# MULTILINESTRING일 수 있으므로 개별 LINESTRING으로 분리
road_lines <- st_cast(road_geom, "LINESTRING")

road_segments_list <- list()
for (i in seq_along(road_lines)) {
  line_coords <- st_coordinates(road_lines[i])
  line_xy <- line_coords[, c("X", "Y")]
  n_pts <- nrow(line_xy)
  if (n_pts > 1) {
    seg <- cbind(
      line_xy[-n_pts, 1], line_xy[-n_pts, 2],
      line_xy[-1, 1],     line_xy[-1, 2]
    )
    road_segments_list[[i]] <- seg
  }
}
road_segments <- do.call(rbind, road_segments_list)

# 모든 세그먼트 합치기
all_segments <- rbind(outer_segments, road_segments)

ubnd <- list(
  x = outer_xy[, 1],
  y = outer_xy[, 2],
  road_x = road_xy[, 1],    # 원래 코드 호환: river → road
  road_y = road_xy[, 2],
  all_segments = all_segments
)

cat(sprintf("\nubnd 생성 완료: 외곽 %d세그먼트 + 도로 %d세그먼트 = 총 %d세그먼트\n",
            nrow(outer_segments), nrow(road_segments), nrow(all_segments)))

# ============================================================
# 7. 거리 행렬 계산
# ============================================================
# 전체 좌표 합치기 (train + test)
coords_all_pts <- rbind(coordstrain, coords_test)
colnames(coords_all_pts) <- c("lon", "lat")

cat("\n========================================\n")
cat("dist_mat_all 계산 시작\n")
cat(sprintf("전체 포인트: %d (train: %d, test: %d)\n",
            nrow(coords_all_pts), ntrain, n_test))
cat("========================================\n\n")

t_start <- Sys.time()

dist_mat_all <- gdist_compound(
  coords  = coords_all_pts,
  bnd     = ubnd,
  nx      = 80,
  ny      = 80,
  k_nn    = 40,  # 고립 노드(Isolated nodes) 방지를 위해 탐색 이웃 수를 10에서 40으로 증가
  crs     = NULL,
  return_both = FALSE,
  n_cores = NULL   # NULL = 자동 감지 (코어 수 - 1)
)

library(ggplot2)

# 1. 격자점(Grid/Knots) 데이터를 데이터프레임으로 변환
pts_df <- data.frame(
  lon = ubnd$x,
  lat = ubnd$y
)

# 2. 선분(Segments) 데이터를 데이터프레임으로 변환
# all_segments의 4개 열이 각각 시작(x1, y1)과 끝(x2, y2)이라고 가정
seg_df <- as.data.frame(ubnd$all_segments)
colnames(seg_df) <- c("x1", "y1", "x2", "y2")

# 3. ggplot으로 시각화
ggplot() +
  # 장애물 및 경계 선분 그리기 (파란색 반투명 선)
  geom_segment(data = seg_df, aes(x = x1, y = y1, xend = x2, yend = y2), 
               color = "blue", alpha = 0.5, linewidth = 0.3) +
  
  # 기준이 되는 공간 격자점 찍기 (검은색 작은 점)
  geom_point(data = pts_df, aes(x = lon, y = lat), 
             color = "black", size = 0.5, alpha = 0.5) +
  
  theme_minimal() +
  labs(title = "거리 계산을 위한 공간 제약 선분 및 노드(Nodes)",
       x = "Longitude", y = "Latitude")


t_end <- Sys.time()
cat(sprintf("\n소요 시간: %.1f초\n", as.numeric(difftime(t_end, t_start, units = "secs"))))
cat(sprintf("dist_mat_all: %d × %d 행렬\n", nrow(dist_mat_all), ncol(dist_mat_all)))

# ============================================================
# 8. 변수 이름 맞추기 (모델 호환)
# ============================================================
n = ntrain
coords = coordstrain
X = Xtrain
Y = Ytrain

n_ho <- n_test
coords_ho <- coords_test
X_ho <- X_test
Y_ho <- Y_test

# ============================================================
# 9. 하이퍼파라미터 및 초기값 설정
# ============================================================
init_val = list()
init_val[['sigmasq_y']] = 1  # 노이즈 분산 초기값

nu = 3; q = 0.9
M = 50
hyperpar = c()
hyperpar['sigmasq_mu'] = (0.5/(2*sqrt(M)))^2
hyperpar['q'] = q
hyperpar['nu'] = nu
hyperpar['M'] = M
hyperpar['alpha'] = 0.95
hyperpar['beta'] = 2
hyperpar['numcut'] = 100
hyperpar['prob_split_by_x'] = min(p / (p + 2), 0.85)

# ============================================================
# 10. 공간 그래프 생성 (Spatial Knots + CDT)
# ============================================================
n_knot = rep(100, M)
coords_knots = list()
graphs = list()
knot_idx = list()
set.seed(1234)
for (m in 1:M) {
  # 훈련 데이터에서 knot 서브샘플링
  knot_idx[[m]] = sample.int(n, n_knot[m])
  coords_knots[[m]] = coords[knot_idx[[m]], ]
  dist_mat_knot = dist_mat_all[knot_idx[[m]], knot_idx[[m]]]
  
  # CDT 그래프 생성
  mesh = gen2dMesh_compound2(coords_knots[[m]], ubnd)
  graph0 = constrainedDentri(n_knot[m], mesh,
                             gaurantee_connected = T, dist_mat = dist_mat_knot)
  
  # weight 속성 보장
  if (ecount(graph0) > 0 && is.null(edge_attr(graph0, "weight"))) {
    el <- as_edgelist(graph0)
    E(graph0)$weight <- dist_mat_knot[el]
  }
  
  E(graph0)$eid = as.integer(1:ecount(graph0))
  V(graph0)$vid = as.integer(1:vcount(graph0))
  graphs[[m]] = graph0
}

# 그래프 연결성 확인
for (m in 1:M) {
  if (components(graphs[[m]])$no != 1)
    stop(paste("Disconnected graph:", m))
}

# 관측치를 가장 가까운 knot에 할당
projections = array(0, dim = c(n, M))
projections_ho = array(0, dim = c(n_ho, M))
for (m in 1:M) {
  cdist_mat_knots = dist_mat_all[1:n, knot_idx[[m]]]
  projections[, m] = apply(cdist_mat_knots, 1, which.min)
  
  cdist_mat_ho_knots = dist_mat_all[(n + 1):(n + n_ho), knot_idx[[m]]]
  projections_ho[, m] = apply(cdist_mat_ho_knots, 1, which.min)
}

# mesh 확인
library(fdaPDE)
plot(mesh, main = paste("mesh (Tree", M, ")"))

# ============================================================
# 11. BAMDT 모델 학습
# ============================================================
MCMC = 1000
BURNIN = 500
THIN = 5

model = Model$new(Y, X, graphs, projections, hyperpar, X_ho, projections_ho)
model$Fit(init_val, MCMC, BURNIN, THIN, seed = 12345)

# ============================================================
# 12. 예측 결과 시각화
# ============================================================
Y_ho_hat = colMeans(model$Y_new_out)
val_range <- range(c(Y_ho, Y_ho_hat), na.rm = TRUE)

# 예측값 플롯
ggplot() +
  geom_sf(data = seoul_boundary, fill = NA, color = "black", linewidth = 1) +
  geom_sf(data = roads_clipped, color = "grey40", linewidth = 0.4, alpha = 0.5) +
  geom_point(aes(x = lon, y = lat, col = Y_ho_hat),
             data = data.frame(lon = coords_ho[,1], lat = coords_ho[,2])) +
  scale_color_gradientn(colors = rainbow(5), limits = val_range) +
  labs(title = "서울 주택 가격 예측 (BAMDT Prediction)",
       x = "Longitude", y = "Latitude", col = "매매가\n(만원)") +
  theme_minimal()

# 실제값 플롯
ggplot() +
  geom_sf(data = seoul_boundary, fill = NA, color = "black", linewidth = 1) +
  geom_sf(data = roads_clipped, color = "grey40", linewidth = 0.4, alpha = 0.5) +
  geom_point(aes(x = lon, y = lat, col = Y_ho),
             data = data.frame(lon = coords_ho[,1], lat = coords_ho[,2])) +
  scale_color_gradientn(colors = rainbow(5), limits = val_range) +
  labs(title = "서울 주택 가격 실제값 (Actual Data)",
       x = "Longitude", y = "Latitude", col = "매매가\n(만원)") +
  theme_minimal()

# 훈련 데이터 플롯
ggplot() +
  geom_sf(data = seoul_boundary, fill = NA, color = "black", linewidth = 1) +
  geom_sf(data = roads_clipped, color = "grey40", linewidth = 0.4, alpha = 0.5) +
  geom_point(aes(x = lon, y = lat, col = Y),
             data = data.frame(lon = coords[,1], lat = coords[,2])) +
  scale_color_gradientn(colors = rainbow(5), limits = val_range) +
  labs(title = "서울 주택 가격 훈련 데이터 (Training Data)",
       x = "s_1", y = "s_2") +
  theme_minimal()

# feature importance
cat("\n=== Feature Importance ===\n")
colMeans(model$importance_out)

imp <- colMeans(model$importance_out)
imp_percent <- (imp / sum(imp)) * 100

# 결과 확인
round(imp_percent, 2)

# ============================================================
# 15. 기본 Random Forest 모델 학습 및 성능 비교
# ============================================================
# 주의: randomForest 패키지가 없다면 먼저 설치해 주세요.
# install.packages("randomForest")
library(randomForest)

cat("\n========================================\n")
cat("Random Forest 모델 학습 시작\n")
cat("========================================\n")

# 1. RF 모델을 위한 데이터프레임 명시적 구성
# (Xtrain과 coordstrain에서 정확히 요청한 변수만 뽑아서 구성)
train_df <- data.frame(
  avg_sales  = Ytrain,
  m2         = Xtrain[, "m2"],
  households = Xtrain[, "households"],
  p          = Xtrain[, "p"],
  buildDate  = Xtrain[, "buildDate"],
  lng        = coordstrain[, "lng"],
  lat        = coordstrain[, "lat"]
)

test_df <- data.frame(
  m2         = X_test[, "m2"],
  households = X_test[, "households"],
  p          = X_test[, "p"],
  buildDate  = X_test[, "buildDate"],
  lng        = coords_test[, "lng"],
  lat        = coords_test[, "lat"]
)

# 2. RF 모델 학습
set.seed(2026)
rf_model <- randomForest(
  avg_sales ~ ., 
  data = train_df, 
  ntree = 500,           
  importance = TRUE      
)

# 3. Test 데이터 예측 (Y_test 사용)
rf_Y_hat <- predict(rf_model, newdata = test_df)

# 4. RF 예측 성능 평가 계산
rf_RMSE <- sqrt(mean((Y_test - rf_Y_hat)^2))
rf_MAE  <- mean(abs(Y_test - rf_Y_hat))
rf_MSPE <- mean(((Y_test - rf_Y_hat) / Y_test)^2)
rf_MAPE <- mean(abs((Y_test - rf_Y_hat) / Y_test)) * 100
cat("\n=== Random Forest 예측 성능 ===\n")
cat(sprintf("RMSE       : %.2f\nMAE        : %.2f\nMSPE       : %.6f\nMAPE       : %.2f%%\n",
            rf_RMSE, rf_MAE, rf_MSPE, rf_MAPE))

# predict.all = TRUE 옵션을 사용하여 500개 나무의 개별 예측값을 매트릭스로 받습니다.
rf_pred_all <- predict(rf_model, newdata = test_df, predict.all = TRUE)

# 분포 추정값 (CRPS용 앙상블 매트릭스: 데이터 개수 x 500개 나무)
rf_ensemble_matrix <- rf_pred_all$individual

# 5. RF CRPS (확률적 예측 성능) 계산
rf_CRPS_vec <- crps_sample(y = Y_test, dat = rf_ensemble_matrix)
rf_mean_CRPS <- mean(rf_CRPS_vec)
rf_relative_crps_percent <- (rf_mean_CRPS / mean(Y_test))

# 6. 결과 출력 및 BAMDT와 비교
cat("\n=== Random Forest 예측 성능 ===\n")
cat(sprintf(
  "RMSE       : %.2f\nMAE        : %.2f\nMSPE       : %.6f\nMAPE       : %.2f%%\nmean CRPS  : %.4f\nmean CRPS%% : %.4f\n",
  rf_RMSE, rf_MAE, rf_MSPE, rf_MAPE, rf_mean_CRPS, rf_relative_crps_percent
))

mean_y <- mean(Y_test)
var_y  <- var(Y_test)
sd_y   <- sd(Y_test)

# 깔끔하게 출력
cat(sprintf("데이터 개수(n)  : %d개\n", length(Y_test)))
cat(sprintf("평균 (Mean)     : %.2f (만원)\n", mean_y))
cat(sprintf("분산 (Variance) : %.2f\n", var_y))
cat(sprintf("표준편차 (SD)   : %.2f (만원)\n\n", sd_y))

# 최소값, 1사분위수, 중앙값, 3사분위수, 최대값 등 전체 요약 확인
cat("--- 요약 통계량 (Summary) ---\n")
print(summary(Y_test))

# ============================================================
# 13. 예측 성능 평가
# ============================================================
RMSE <- sqrt(mean((Y_ho - Y_ho_hat)^2))
MAE  <- mean(abs(Y_ho - Y_ho_hat))
MSPE <- mean(((Y_ho - Y_ho_hat) / Y_ho)^2)
MAPE <- mean(abs((Y_ho - Y_ho_hat) / Y_ho)) * 100

library(scoringRules)
ensemble_matrix <- t(model$Y_new_out)
CRPS_vec <- crps_sample(y = Y_ho, dat = ensemble_matrix)
mean_CRPS <- mean(CRPS_vec)
relative_crps_percent <- (mean_CRPS / mean(Y_ho))

cat("\n=== 예측 성능 ===\n")
cat(sprintf(
  "RMSE       : %.2f\nMAE        : %.2f\nMSPE       : %.6f\nMAPE       : %.2f%%\nmean CRPS  : %.4f\nmean CRPS%% : %.4f\n",
  RMSE, MAE, MSPE, MAPE, mean_CRPS, relative_crps_percent
))

# ============================================================
# 14. MST 시각화 (m번째 트리)
# ============================================================
library(ggplot2)

plot_mst <- function(coords_knots, graph, mst_graph, ubnd, title = "MST") {
  el_all <- as_edgelist(graph)
  edges_all <- data.frame(
    x1 = coords_knots[el_all[,1], 1], y1 = coords_knots[el_all[,1], 2],
    x2 = coords_knots[el_all[,2], 1], y2 = coords_knots[el_all[,2], 2]
  )
  
  el_mst <- as_edgelist(mst_graph)
  edges_mst <- data.frame(
    x1 = coords_knots[el_mst[,1], 1], y1 = coords_knots[el_mst[,1], 2],
    x2 = coords_knots[el_mst[,2], 1], y2 = coords_knots[el_mst[,2], 2]
  )
  
  pts <- data.frame(lon = coords_knots[,1], lat = coords_knots[,2])
  
  ggplot() +
    geom_boundary(ubnd) +
    geom_sf(data = roads_clipped, color = "blue", linewidth = 0.5, alpha = 0.6) +
    geom_segment(aes(x=x1, y=y1, xend=x2, yend=y2), data=edges_all,
                 color="grey80", linewidth=0.3) +
    geom_segment(aes(x=x1, y=y1, xend=x2, yend=y2), data=edges_mst,
                 color="red", linewidth=0.6) +
    geom_point(aes(x=lon, y=lat), data=pts, size=1) +
    labs(title=title, x="lon", y="lat") +
    theme_minimal()
}

m <- 40
g <- graphs[[m]]

if (is.null(edge_attr(g, "weight"))) {
  el <- as_edgelist(g)
  E(g)$weight <- dist_mat_all[knot_idx[[m]], knot_idx[[m]]][el]
}

mst_g <- mst(g)

plot_mst(coords_knots[[m]], g, mst_g, ubnd,
         title = paste("Tree", m, ": CDT (grey) + MST (red)"))
