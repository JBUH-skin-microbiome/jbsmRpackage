# AGENTS.md — jbsmRpackage

JBUH Skin Microbiome Lab 공용 R 패키지. 연구실 분석/시각화 함수는 **여기에만** 둔다.
사람과 AI 에이전트(Claude, Codex 등) 모두 이 규칙을 따른다.

## 가장 중요한 규칙: 원본 함수는 그대로 둔다
- 함수 이름, 인자, 기본값, 출력 형태, 그림 모양을 **임의로 바꾸지 않는다.** 리팩터링, 이름 정리, "더 나은 버전으로 통합" 금지.
- 허용되는 수정은 세 가지뿐이고, 수정한 줄에는 반드시 `# [jbsm fix] 이유` 주석을 단다.
  1. 패키지에서 돌아가게 하는 수정: `library()` 제거, `pkg::` 붙이기, DESCRIPTION 등록
  2. 실행 에러 수정: 없는 함수 호출, 특정 열이 없을 때 멈추는 문제 등
  3. 결과가 틀리는 명백한 버그 수정: 하드코딩된 열 이름, 검정 단위 오류 등
- 주석을 코드 줄 끝에 붙일 때는 그 줄이 `%>%`, `+`, `,`로 끝나지 않는지 확인한다. 주석이 연산자를 먹으면 파이프가 끊긴다. 가능하면 주석은 **윗줄에 따로** 쓴다.
- 기능을 바꾸거나 새 버전을 만들고 싶으면 기존 함수는 두고 **새 이름의 함수를 추가**한다. 기존 결과가 바뀌는 수정은 반드시 사용자에게 먼저 확인한다.

## 구조 (기능별)
```
R/
  preprocessing.R           taxonomy 정리, 필터, ASV ID, decontam 보조, 요약
  alpha_diversity.R         알파 다양성 표 / 그림 / 통계, rarefaction
  beta_diversity.R          PCoA + PERMANOVA/PERMDISP, envfit, pairwise, dendrogram
  taxa_composition.R        조성 표, 누적 막대그래프
  differential_abundance.R  mean_plot, taxon별 검정, volcano, ANCOM-BC2 표/그림
  ancombc2_plot.R, abc2_helpers.R   abc2_plot
  utils.R                   %!in%, p-value 표기, 테마, pptx 저장, sessionInfo
  jbsmRpackage-package.R    import 목록, globalVariables
tests/testthat/             phyloseq::GlobalPatterns 스모크 테스트
docs/function_inventory.md  함수 목록, 출처, 수정·삭제 내역
```
- 같은 기능의 함수는 **하나만** 둔다. 중복이 생기면 차이점을 정리해 연구실에 먼저 물어보고 정한다.
- 함수마다 roxygen에 `Original:` 출처를 적는다.
- 요청받은 변경은 `# [jbsm change]`, 에러/버그 수정은 `# [jbsm fix]`로 표시한다.

## 함수 추가 절차
1. 이미 있는지 확인: `docs/function_inventory.md`, `ls("package:jbsmRpackage")`
2. 원본 코드를 그대로 붙이고, 함수 위에 roxygen(`#' 제목`, `#' @param`, `#' @export`)만 추가
3. 함수 안의 `library()`/`require()`는 지우고, 쓰는 패키지를 DESCRIPTION Imports(또는 Suggests)에 추가
4. 실행:
```r
devtools::document()   # NAMESPACE, man/ 재생성 (직접 수정 금지)
devtools::test()       # 전부 통과
devtools::check()      # ERROR 0
```
5. `tests/testthat/`에 최소 1개 테스트, `docs/function_inventory.md`에 한 줄 추가, DESCRIPTION `Version` 올리기

## 참고
- 원본 스크립트의 한국어 주석은 그대로 둔다 (check에서 non-ASCII WARNING이 나오는 것은 알고 있는 사항).
- 설치: `devtools::install_github("JBUH-skin-microbiome/jbsmRpackage")`
