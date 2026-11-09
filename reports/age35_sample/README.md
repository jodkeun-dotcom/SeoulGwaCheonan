# 대상자 선정 흐름도

![2024년 국민건강영양조사 대상자 선정 흐름도](selection_flow.png)

- [발표·보고서용 PNG](selection_flow.png) · [원본 집계표](selection_flow.csv)
- 2024 건강설문·검진 자료의 만 35세 이상을 분석한다. 영양조사는 사용하지 않는다.
- 모든 인원은 **비가중 실제 표본 수**다. 각 제외 인원은 바로 앞 단계에서 새로 제외된 인원으로, 단계 간 중복 집계하지 않는다.
- 35세 이상이며 Y·비만 유형이 유효한 후보 4,488명에서 공변량 결측으로 520명(506+14명)을 추가 제외하여 최종 3,968명이 남았다.
- 실제 NA가 있는 최종 모형 변수를 기준으로 완전사례를 선정한다. 가족력 ‘모름’은 별도 범주로 유지한다.
- 공식 Y 판정 조건 때문에 결측인 사람은 Y 결측 단계에서 제외하며 임신·공복시간 등 같은 사유로 다시 제외하지 않는다.
- 모형 1~3은 같은 3,968명을 사용한다. 복합표본 분석은 전체 자료로 설계를 만든 뒤 이 분석영역을 선택한다.

## 재생성

원자료 없이 저장소 루트에서 아래를 실행하면 확정 집계표의 수치로 PNG를 다시 만든다. 원자료나 선정 기준을 변경했다면 먼저 `R/check_age35_sample.R`로 CSV를 재생성한다.

```r
source("R/draw_selection_flow.R", encoding = "UTF-8")
draw_selection_flow()
```

그림의 숫자는 `selection_flow.csv`에서 읽고, 단계별 차이와 최종 인원 합계를 검증한다. 이 버전은 기존에 확정한 6단계 선정 구조를 표현한다. 단계 구조 자체를 바꾸면 그림의 단계명과 주석도 함께 수정해야 한다.

`source()`는 함수만 정의하며 커밋된 그림을 덮어쓰지 않는다. `draw_selection_flow()`의 기본 출력은 Git에서 제외되는 `reports/age35_sample/local/`이다. 검토용 그림을 갱신할 때만 `draw_selection_flow(output_dir = "reports/age35_sample")`를 명시한다.

글꼴은 macOS에서 AppleGothic, Windows에서 Malgun Gothic을 선택한다. 그 외 환경은 `sans`가 기본이므로 설치된 한글 글꼴을 `font_family`로 지정한다. 예: `draw_selection_flow(font_family = "Noto Sans CJK KR")`. 운영체제에 맞는 글꼴이 실제 설치되어 있어야 한다.

렌더링 확인 환경은 macOS, R 4.6.1, Quartz, AppleGothic이다. Windows 글꼴 선택 분기는 코드로 반영했으며 Windows에서의 실제 렌더링 확인은 팀원 재리뷰가 필요하다.

## 사용할 그림

통합 분석 보고서의 기본 흐름도는 `reports/week2_integration/selection_flow.png`(PR #21)를 사용한다. 이 폴더의 그림은 같은 선정 기준을 발표 자료에 넣기 위한 별도 배치다. 두 그림의 숫자는 모두 확정한 `selection_flow.csv`에 맞춘다.
