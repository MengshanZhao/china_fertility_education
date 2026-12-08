# Province-year inputs to the instrument.
# (1) Number of regular higher education institutions by province and year.
#     2000-2020: China City Statistical Yearbook, city-level counts summed to provinces.
#     1993-1999: provincial counts (province_college_9398.xlsx).
#     Four province-year counts are recording errors and are replaced by the average of the adjacent years:
#     Heilongjiang 2002 (68; 38 in 2001 and 54 in 2003), Hunan 1998 (36; 46 in 1997 and 50 in 1999),
#     Guizhou 2003 (27; 20 in 2002 and 18 in 2004), Yunnan 2008 (15; 54 in 2007 and 52 in 2009).
# (2) Provincial year-end resident population (10,000 persons). The official series starts in 2000
#     (province_population_2000_2023.xlsx); for 1990-1999 the 2000 value is projected backward with the province's
#     1999 natural growth rate (China Statistical Yearbook 2000, table 4-3). Before 1997 the college counts for Sichuan
#     include Chongqing, so Sichuan's population for those years includes Chongqing's.
# Outputs: data/derived/province_college.csv (Province, Year, no_college), data/derived/province_population.csv (Province_EN, Year, population)
if (!exists("ROOT")) source("code/00_setup.R")

city <- read_excel(file.path(RAW_PROV, "city_control_00_20.xlsx"))
prov_col <- "省份"; year_col <- "年份"; hei_col <- "普通高等学校（所）全市"
province_data <- city %>% select(where(is.numeric), all_of(c(prov_col, year_col))) %>%
  group_by(across(all_of(c(prov_col, year_col)))) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
province_map <- data.frame(
  Chinese = c("四川省","广东省","湖北省","吉林省","内蒙古自治区","江苏省","黑龙江省","云南省",
              "山东省","新疆维吾尔自治区","山西省","浙江省","北京","福建省","上海市","湖南省",
              "辽宁省","安徽省","天津","河南省","陕西省","广西壮族自治区","河北省","西藏自治区",
              "青海省","甘肃省","江西省","重庆市","贵州省","宁夏回族自治区","海南省"),
  English = c("Sichuan","Guangdong","Hubei","Jilin","Inner Mongolia","Jiangsu","Heilongjiang","Yunnan",
              "Shandong","Xinjiang Uygur Autonomous Region","Shanxi","Zhejiang","Beijing","Fujian","Shanghai","Hunan",
              "Liaoning","Anhui","Tianjin","Henan","Shaanxi","Guangxi Zhuang Autonomous Region","Hebei","Tibet",
              "Qinghai","Gansu","Jiangxi","Chongqing","Guizhou","Ningxia Hui Autonomous","Hainan"), stringsAsFactors = FALSE)
names(province_data)[names(province_data) == prov_col] <- "Chinese"
college_0020 <- province_data %>% left_join(province_map, by = "Chinese") %>%
  transmute(Province = English, Year = .data[[year_col]], no_college = .data[[hei_col]])
p9398 <- read_excel(file.path(RAW_PROV, "province_college_9398.xlsx"))
college_9398 <- data.frame(Province = p9398$Province, Year = p9398[[year_col]], no_college = suppressWarnings(as.numeric(p9398[[hei_col]])))
college <- bind_rows(college_0020, college_9398) %>% mutate(Province = str_to_title(Province), no_college = as.numeric(no_college)) %>%
  mutate(no_college = case_when(Province == "Heilongjiang" & Year == 2002 ~ (38 + 54) / 2,
                                Province == "Hunan" & Year == 1998 ~ (46 + 50) / 2,
                                Province == "Yunnan" & Year == 2008 ~ (54 + 52) / 2,
                                Province == "Guizhou" & Year == 2003 ~ (20 + 18) / 2, TRUE ~ no_college))
write.csv(college, file.path(DERIVED, "province_college.csv"), row.names = FALSE)
cat("province-year college counts:", nrow(college), "rows\n")

# ---------- provincial population ----------
yb <- data.frame(
  code = c(110000,120000,130000,140000,150000,210000,220000,230000,310000,320000,330000,340000,350000,360000,370000,
           410000,420000,430000,440000,450000,460000,500000,510000,520000,530000,540000,610000,620000,630000,640000,650000),
  Province_EN = c("Beijing","Tianjin","Hebei","Shanxi","Inner Mongolia","Liaoning","Jilin","Heilongjiang","Shanghai","Jiangsu",
                  "Zhejiang","Anhui","Fujian","Jiangxi","Shandong","Henan","Hubei","Hunan","Guangdong","Guangxi Zhuang Autonomous Region",
                  "Hainan","Chongqing","Sichuan","Guizhou","Yunnan","Tibet","Shaanxi","Gansu","Qinghai","Ningxia Hui Autonomous",
                  "Xinjiang Uygur Autonomous Region"),
  ngr1999 = c(0.90,2.95,6.73,9.86,7.24,3.33,5.23,5.06,-1.10,3.56,4.29,8.60,5.21,9.49,4.81,7.72,5.20,4.60,9.92,8.03,12.03,4.96,
              6.78,14.24,11.66,15.80,6.13,9.17,13.90,12.32,11.80), stringsAsFactors = FALSE)   # natural growth rate, per mille
x <- read_excel(file.path(RAW_PROV, "province_population_2000_2023.xlsx"), sheet = 1)
res <- data.frame(code = as.numeric(x[[1]]), Year = as.numeric(x[[6]]), pop_res = as.numeric(x[[8]])) %>% filter(Year >= 2000)
pop <- expand.grid(Province_EN = yb$Province_EN, Year = 1990:2021, stringsAsFactors = FALSE) %>%
  left_join(yb, by = "Province_EN") %>% left_join(res, by = c("code", "Year")) %>%
  left_join(res %>% filter(Year == 2000) %>% select(code, res2000 = pop_res), by = "code") %>%
  mutate(population = ifelse(Year >= 2000, pop_res, res2000 * (1 + ngr1999 / 1000)^(-(2000 - Year))))
cq <- pop %>% filter(Province_EN == "Chongqing") %>% select(Year, cq = population)
pop <- pop %>% left_join(cq, by = "Year") %>%
  mutate(population = ifelse(Province_EN == "Sichuan" & Year <= 1996, population + cq, population)) %>%
  select(Province_EN, Year, population)
write.csv(pop, file.path(DERIVED, "province_population.csv"), row.names = FALSE)
cat("province-year population:", nrow(pop), "rows\n")
