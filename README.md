# PRISM / Data1 연구 대시보드

Spotify 차트 데이터를 분석한 R Shiny 앱입니다.

## 실행

필요 패키지:

```r
install.packages(c("shiny", "ggplot2", "DT", "bslib"))
```

저장소 폴더에서 실행:

```bash
Rscript run.R
```

접속 주소: http://127.0.0.1:3857/

## 구성

- `app.R`: 앱 시작 파일
- `R/`: UI, 서버, 데이터 로딩 코드
- `data/`: 앱에서 쓰는 가공 데이터
- `www/`: CSS, JS, 그림
- `scripts/`: 데이터 준비 스크립트 (원천 데이터는 저장소에 없음)
- `tests/`: 검증 스크립트와 기록
- `DATA1_*.md`: 스토리라인, 발표 자료, 변경·테스트 기록
