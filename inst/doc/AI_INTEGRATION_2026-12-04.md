# jjstat 통합 기록 (2026-12-04)

원본: `E:/Rwork/02_OutAna/edu_kk/R_AI_Clients_Markdown_Viewer/jjstat_integration`

대상: `E:/Rwork/SEM212/jjstat`

## 반영 내용

- MD Pro Viewer 연결 모듈 `R/ai_mdpro.R` 및 UI 자산 3개를 추가했습니다. `ai_md()`, `ollama_md()`, `lmstudio_md()`, `aistudio_md()`, `lemonade_md()`를 공개합니다. 대상의 `ai_md(provider="exaone")`도 기존 EXAONE 공급자를 사용합니다.
- 데이터 또는 질문을 전달한 질문창은 첫 요청을 자동 실행합니다. `auto_run=FALSE`로 수동 실행하며, 기존 응답 복원은 자동 실행하지 않습니다. Web/Tk 두 경로에 적용했습니다.
- 연결 실패 시 현재 주소·포트 및 LM Studio 설정 안내를 표시합니다.
- Web 작업의 순서·이어쓰기 관계·완료 스냅샷을 추가하여 MD Pro 미러링에서 빠른 후속 질문으로 직전 응답이 사라지지 않도록 합니다.
- 대상의 EXAONE, reasoning_effort, 토큰 지표, 내부 함수 roxygen 주석과 AI 문서 연결을 보존합니다. `R/ai_chat.R`, `R/ai_control.R`, `R/ai_providers.R` 및 기존 통계 함수는 그대로 유지합니다.
- 새 MD Pro 검증은 `tools/ai/`에서 패키지 경로를 사용하도록 적용했습니다. 기존 수동 실행 검증에는 `auto_run=FALSE`를 명시했습니다.

## 검증

이번 실행 결과와 제한은 아래와 같습니다.

## 이번 검증 결과 (R 4.4.1 / Windows)

- AI 공개 함수 30개·내부 함수 48개의 주석, namespace와 도움말 검사를 통과했습니다. 기존 export/import/S3 등록과 EXAONE 구현을 보존했습니다.
- 통과한 R 검증: verify_public_api, verify_exaone, verify_providers, verify_metrics, verify_streaming, verify_progress, verify_stop, verify_math, verify_bold, verify_console, verify_windows, verify_autorun. AI 생성은 모의 서버입니다.
- Node 수식 검사, Edge/Playwright Web 회귀와 MD Pro --frontend-only 모의 Viewer 검증을 통과했습니다.
- verification/integration-20261204/library에 R CMD INSTALL 후 실제 설치된 namespace의 다섯 공급자 스트리밍/비스트리밍, EXAONE 작업 프로세스, 자산과 도움말을 확인했습니다. verify_documentation.R --installed도 통과했습니다. 기존 사용자 라이브러리는 바꾸지 않았습니다.
- testthat::test_local(reporter="summary"): 실패 0. semptools 로드 불가로 3건 건너뜀, 기존 PLS CFA에서 tidyselect 경고 2건이 있었습니다.
- git diff --check를 통과했습니다. 전체 R CMD check는 이번에 실행하지 않았습니다.

## 검증 제한

실제 AI 생성 및 운영 MD Pro Viewer의 전체 연동은 이번 검증에 포함하지 않았습니다. 8765 포트는 기존 R 4.3.3 서비스(PID 10016)가 사용 중이어서 verify_mdpro.R 전체 실행은 충돌로 중단됐습니다. 기존 서비스는 유지했습니다. 임의 포트의 프런트엔드 검증으로 접기·펼치기, 숨긴 상태 미러링, 편집 보존과 이어쓰기 문서 추가를 확인했습니다.

재현은 패키지 루트에서 다음과 같이 실행합니다. 브라우저 검증에는 PLAYWRIGHT_MODULE을 설치된 Playwright 경로로 설정합니다.

```powershell
Rscript --vanilla tools/ai/verify_documentation.R
Rscript --vanilla tools/ai/verify_autorun.R
Rscript --vanilla tools/ai/verify_web.R
node tools/ai/verify_mdpro.cjs --frontend-only
# 8765 포트가 비어 있는 환경에서 전체 연결 검증
Rscript --vanilla tools/ai/verify_mdpro.R
```

프런트엔드 결과: verification/mdpro/frontend-only-result.json.
Git 커밋·푸시와 기본 R 라이브러리 재설치는 수행하지 않았습니다.
