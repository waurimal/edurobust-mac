# EduRobust

「신뢰할 수 있는 양적연구 with jamovi & EduRobust 모듈」(곽현석)의 분석을 jamovi 메뉴에서 할 수 있게 만든 무료 모듈의 소스이다. 우연의 세계, 연구자의 자유도, 검정력과 표본 크기, 동등성 검정, 가정 바꾸어 보기, 재지 못한 변수의 민감도, 결론을 뒤집는 조건, 도구변수의 민감도, 멀티버스와 명세곡선 등 분석 9개와 실습 자료 4개가 들어 있다.

*EduRobust is a free jamovi module for robustness checks in quantitative research (false positives, power, equivalence tests, sensitivity analysis, multiverse analysis and specification curves), written for a Korean graduate textbook. The interface is in Korean.*

## 폴더

| 자리 | 내용 |
|---|---|
| `edurobust/R` | 분석 코드 |
| `edurobust/jamovi` | 메뉴와 결과표의 정의(yaml) |
| `edurobust/data` | 실습 자료(CSV) |
| `edurobust/tools` | yaml을 만드는 스크립트 |
| `build_windows.sh` | Windows용 빌드 |
| `build_mac.sh`, `smoke.R`, `.github/workflows` | Mac용 빌드와 점검 |

실습 자료는 모두 책을 위해 만든 가상 자료이다. 결과를 실제 프로그램의 효과로 인용하지 않는다.

## 직접 빌드하기

`.jmo` 파일은 운영체제, 칩, jamovi의 판(2.7 = R 4.5.0, 28 = R 4.6.0)마다 따로 만든다.

- **Windows**(Git Bash): `bash build_windows.sh "C:/Program Files/jamovi 2.7.41.0/bin"`
- **Mac**: jamovi와 R을 설치하고 `bash build_mac.sh edurobust ~/Desktop`
- **GitHub Actions**(Mac 4종): Actions → EduRobust macOS → Run workflow

`smoke.R`은 만든 모듈로 분석 9개를 모두 돌려 Windows의 값과 견준다.

## 라이선스

GNU 일반 공중 사용 허가서(GPL) 2판 또는 그 이후 판으로 배포한다. 전문은 [LICENSE](LICENSE)에 있다. 아무런 보증도 하지 않는다.
