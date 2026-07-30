# LÝ DO CHỌN THUẬT TOÁN & PHƯƠNG PHÁP (Tổng quan):
# Tôi sử dụng hệ sinh thái 'tidyverse' vì nó cung cấp các công cụ cực kỳ dễ đọc, 
# hiệu quả và có tính liên kết chặt chẽ cho việc xử lý dữ liệu (dplyr, tidyr) 
# cũng như trực quan hóa dữ liệu (ggplot2).

# Tải các thư viện cần thiết
library(tidyverse)
library(scales) # Dùng để định dạng phần trăm (percent_format) trong biểu đồ ở Q4

# ==============================================================================
# THIẾT LẬP: TẢI VÀ GỘP DỮ LIỆU
# ==============================================================================
# Đọc dữ liệu từ các file CSV
matches_raw <- read_csv("Matches.csv")
stadiums <- read_csv("Stadiums.csv")
teams <- read_csv("Teams.csv")
tournaments <- read_csv("Tournaments.csv")

# Gộp các tập dữ liệu để lấy các cột cần thiết (Country, TournamentName) vào một bảng chung
matches_joined <- matches_raw %>%
  left_join(stadiums, by = "StadiumID") %>%
  left_join(tournaments, by = "TournamentID")

# KIỂM THỬ (TEST): Kiểm tra xem việc gộp bảng có thành công và cấu trúc đã chuẩn chưa
glimpse(matches_joined)

# ==============================================================================
# CÂU HỎI 1: KIỂM TRA VÀ LÀM SẠCH DỮ LIỆU
# ==============================================================================
# LÝ DO CHỌN PHƯƠNG PHÁP: 
# - Hàm `na_if()` kết hợp `across` xử lý rất nhanh việc thay thế ký tự "?" thành NA trên nhiều cột.
# - Dùng `mutate` với `as.factor()` và `as.numeric()` để đảm bảo dữ liệu đúng định dạng phục vụ phân tích.
# - Chọn Biểu đồ Cột (Bar Chart - `geom_bar`) cho HomePenalty vì số bàn thắng là dữ liệu rời rạc (discrete), 
#   phù hợp để đếm tần suất hơn là biểu đồ Histogram liên tục.

matches_clean <- matches_joined %>%
  # Thay thế ký tự "?" bằng giá trị NA cho tất cả các cột dạng chuỗi (character)
  mutate(across(where(is.character), ~na_if(.x, "?"))) %>% # ? nó là lỗi nhập liệu thì dùng na_if để đưa về đúng chuẩn NA
  # Chuyển đổi các cột phân loại sang dạng Factor
  mutate(
    Result = as.factor(Result),
    Stage = as.factor(Stage),
    Country = as.factor(Country),
    ExtraTime = as.factor(ExtraTime)
  ) %>%
  # Chuyển các cột Penalty sang định dạng số (numeric) và thay thế NA bằng 0
  mutate(
    HomePenalty = as.numeric(HomePenalty),
    AwayPenalty = as.numeric(AwayPenalty),
    HomePenalty = replace_na(HomePenalty, 0),
    AwayPenalty = replace_na(AwayPenalty, 0)
  )

class(matches_raw$HomePenalty)

class(matches_clean$HomePenalty)

# KIỂM THỬ (TEST): Kiểm tra lại xem dấu "?" đã hết chưa, định dạng đúng chưa và Penalty NA đã thành 0 chưa
summary(matches_clean %>% select(Result, Stage, Country, ExtraTime, HomePenalty))

# Trực quan hóa dữ liệu cho Câu 1
penalty_matches <- matches_clean %>%
  # Lọc ra các trận đấu phải phân định bằng loạt sút luân lưu (Penalty)
  filter(PenaltyShootout == "TRUE" | PenaltyShootout == TRUE)

# Vẽ biểu đồ phân phối số bàn thắng Penalty của đội nhà
ggplot(penalty_matches, aes(x = as.factor(HomePenalty))) +
  geom_bar(fill = "steelblue", color = "black") +
  labs(
    title = "Phân phối số bàn thắng Luân lưu của Đội nhà (Home Team)",
    x = "Số bàn thắng (Đội nhà)",
    y = "Tần suất (Số trận)"
  ) +
  theme_minimal()

# ==============================================================================
# CÂU HỎI 2: PHÂN PHỐI ĐIỂM SỐ CỦA ĐỘI NHÀ
# ==============================================================================
# LÝ DO CHỌN PHƯƠNG PHÁP: 
# - Sử dụng `facet_wrap` để tách rời biểu đồ Histogram theo từng Giai đoạn (Stage) và Giải đấu (Tournament) một cách rõ ràng.
# - Hàm `case_when` hoạt động theo cơ chế vector, rất dễ đọc và tối ưu để phân nhóm các giá trị số liên tục thành các danh mục.

# Biểu đồ Histogram 1: Phân phối điểm số Đội nhà theo Giai đoạn thi đấu (Stage)
ggplot(matches_clean, aes(x = HomeTeamScore)) +
  geom_histogram(binwidth = 1, fill = "darkgreen", color = "black") +
  facet_wrap(~Stage, scales = "free_y") +
  labs(title = "Phân phối điểm số Đội nhà theo Giai đoạn", x = "Điểm Đội nhà", y = "Số lượng") +
  theme_minimal()

# Biểu đồ Histogram 2: Phân phối điểm số Đội nhà theo Tên Giải đấu
ggplot(matches_clean, aes(x = HomeTeamScore)) +
  geom_histogram(binwidth = 1, fill = "purple", color = "black") +
  facet_wrap(~TournamentName, scales = "free_y") +
  labs(title = "Phân phối điểm số Đội nhà theo Tên Giải đấu", x = "Điểm Đội nhà", y = "Số lượng") +
  theme_minimal()

# Tạo nhóm cho điểm số của Đội khách (AwayTeamScore)
matches_grouped <- matches_clean %>%
  mutate(AwayScoreGroup = case_when(
    AwayTeamScore <= 1 ~ "0-1 goals",
    AwayTeamScore >= 2 & AwayTeamScore <= 3 ~ "2-3 goals",
    AwayTeamScore >= 4 ~ "4 or more goals",
    TRUE ~ "Unknown"
  )) %>%
  # Ép kiểu factor và sắp xếp thứ tự logic để khi vẽ biểu đồ không bị lộn xộn
  mutate(AwayScoreGroup = factor(AwayScoreGroup, levels = c("0-1 goals", "2-3 goals", "4 or more goals")))

# Biểu đồ Histogram 3: Phân phối điểm Đội nhà dựa trên Nhóm điểm Đội khách
ggplot(matches_grouped, aes(x = HomeTeamScore)) +
  geom_histogram(binwidth = 1, fill = "coral", color = "black") +
  facet_wrap(~AwayScoreGroup) +
  labs(title = "Phân phối điểm Đội nhà theo Nhóm điểm Đội khách", x = "Điểm Đội nhà", y = "Số lượng") +
  theme_minimal()

# ==============================================================================
# CÂU HỎI 3: PHÂN TÍCH ĐỘI BÓNG ĐÁ LUÂN LƯU
# ==============================================================================
# LÝ DO CHỌN PHƯƠNG PHÁP: 
# - Hàm `count()` là cách viết tắt gọn gàng của tổ hợp `group_by` và `summarise(n())`.
# - Lệnh `left_join` giúp đối chiếu ID một cách an toàn để lấy Tên đội và Mã đội từ file Teams.csv.

# Tìm Top 5 Đội nhà tham gia đá Penalty nhiều nhất
top_home_penalties <- penalty_matches %>%
  count(HomeTeamID, name = "NumberOfMatches") %>%
  arrange(desc(NumberOfMatches)) %>%
  slice_head(n = 5) %>% # Dùng slice_head thay vì head() an toàn hơn trong hệ sinh thái tidyverse
  left_join(teams, by = c("HomeTeamID" = "TeamID")) %>%
  select(TeamName, TeamCode, NumberOfMatches)

# Tìm Top 5 Đội khách tham gia đá Penalty nhiều nhất
top_away_penalties <- penalty_matches %>%
  count(AwayTeamID, name = "NumberOfMatches") %>%
  arrange(desc(NumberOfMatches)) %>%
  slice_head(n = 5) %>%
  left_join(teams, by = c("AwayTeamID" = "TeamID")) %>%
  select(TeamName, TeamCode, NumberOfMatches)

# KIỂM THỬ (TEST): In kết quả ra Console để xem
print("--- Top 5 Đội đá Penalty sân nhà ---")
print(top_home_penalties)
print("--- Top 5 Đội đá Penalty sân khách ---")
print(top_away_penalties)

# ==============================================================================
# CÂU HỎI 4: PHÂN TÍCH CÁC YẾU TỐ ẢNH HƯỞNG ĐẾN KẾT QUẢ TRẬN ĐẤU
# ==============================================================================
# LÝ DO CHỌN PHƯƠNG PHÁP: 
# - Các yếu tố được chọn: Hiệp phụ (ExtraTime) và Giai đoạn thi đấu (Stage).
# - Chọn biểu đồ Cột chồng 100% (Stacked Bar Chart với `position = "fill"`) vì nó giúp trực quan hóa 
#   "Tỷ lệ phần trăm" của các kết quả (Thắng/Hòa/Thua) một cách rõ ràng, bất kể tổng số trận 
#   ở mỗi giai đoạn có sự chênh lệch lớn hay nhỏ.

# Lọc bỏ các dòng có Kết quả (Result) là NA để phân tích và vẽ biểu đồ chính xác
analysis_data <- matches_clean %>%
  filter(!is.na(Result))

# Trực quan hóa Yếu tố 1: Hiệp phụ (ExtraTime) ảnh hưởng tới Kết quả (Result)
ggplot(analysis_data, aes(x = ExtraTime, fill = Result)) +
  geom_bar(position = "dodge") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Tỷ lệ Kết quả trận đấu theo việc Có/Không có Hiệp phụ",
    x = "Trận đấu có bước vào Hiệp phụ không?",
    y = "Tỷ lệ phần trăm"
  ) +
  theme_minimal()

# thay doi cho nhanh sub

# Trực quan hóa Yếu tố 2: Giai đoạn thi đấu (Stage) ảnh hưởng tới Kết quả (Result)
ggplot(analysis_data, aes(x = Stage, fill = Result)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = percent_format()) +
  coord_flip() + # Đảo ngược trục x và y để dễ đọc tên các Giai đoạn (Stage) dài
  labs(
    title = "Tỷ lệ Kết quả trận đấu theo Giai đoạn thi đấu",
    x = "Giai đoạn thi đấu",
    y = "Tỷ lệ phần trăm"
  ) +
  theme_minimal()