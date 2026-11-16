# 후보 통합 점검의 입력 버전

팀원의 PR을 재현 가능한 입력으로 사용하기 위해, 필요한 R 코드와 정의표만 원문 그대로 복사했다. 원시자료·개인별 자료는 없다. `source_manifest.csv`에 PR·커밋·로컬 스냅숏 해시를 기록한다. PR이 바뀌어도 이 결과가 자동으로 최신 결과가 되는 것은 아니다. 작업 중 PR36은 main에 머지됐으며 이 스냅숏의 생성 규칙과 같다.

- 세은 [PR35](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/35): `01fa1e4fcba5cc17d500bac324f5052b20337f9e`. 후보 정의 코드와 `candidate_list.csv`만 사용한다.
- 민서 [PR36](https://github.com/jodkeun-dotcom/SeoulGwaCheonan/pull/36): `01d7dc2229ea6941f9fa5f96dd20976ee75d8816`. R 코드에 정의표가 포함돼 있다. 이 버전에 조은 재리뷰 승인 완료.
- 공통 전처리: main `2fd9696a2513a1d04008f05019350fcd6cce7c84`. 조은 새 코드는 별도 `R/check_candidates_health.R`다.

`R/merge_candidate_reviews.R`는 먼저 해시를 검증한다. 세은 후보는 유효코드 정의에 따라 원자료에서 같은 후보값을 생성한다. 민서는 공개 함수의 생성·집계 계산을 그대로 실행하고, 마지막 반환식에 메모리의 후보값만 추가하여 결측의 겹침을 계산한다. 후보값·ID·모형객체는 파일로 저장하지 않는다. 민서 함수의 반환 구조가 바뀌면 검사에서 멈춘다.

검토 후 수정본을 쓰려면 원 PR의 변경 내용을 확인한 뒤 스냅숏·manifest를 함께 갱신하고 집계 및 테스트를 재실행한다. 원 PR의 정식 파일을 이 참조 폴더에서 편집하지 않는다.
