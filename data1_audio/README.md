# Data 1 · 음향과 글로벌 확산 (R Shiny)

팀 앱에 붙여볼 수 있는 독립형 Data 1 음향 분석 모듈입니다. 분석 기간은 2017-01-01~2018-12-31이며, PCA·회귀 결과는 미리 계산한 데이터 파일에서 읽습니다.

## 실행 방법

```r
install.packages(c("shiny", "plotly", "ggplot2", "jsonlite"))
shiny::runApp("data1_audio")
```

앱 폴더 구조:

- `app.R`: 단독 실행용 Shiny 앱
- `data1_audio_module.R`: 팀 앱에 합칠 수 있는 UI 및 server 모듈
- `data/`: 앱 표시용 분석 결과

팀 앱에 통합할 때 `data1_audio_module.R`의 `insight_ui()`를 Data 1 내부에 배치하고 `insight_server(input, output)`를 기존 server에 연결하면 됩니다. 모듈은 `data/` 폴더의 사전 계산 결과를 사용합니다.

## 주의

분석표본은 Spotify 차트와 Essentia 음향 자료가 매칭되고 90일 관측 조건을 만족한 곡입니다. 상관관계는 인과효과가 아닙니다. 원본 일별 차트와 전체 음향 원자료는 저장소에 포함하지 않았습니다.
