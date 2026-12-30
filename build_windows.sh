#!/bin/bash
# EduRobust Windows용 빌드(Git Bash). 사용: bash build_windows.sh "<jamovi의 bin 폴더>"
#  예) bash build_windows.sh "C:/Program Files/jamovi 2.7.41.0/bin"
#  만든 파일은 이 폴더에 edurobust_<버전>.jmo로 놓인다. 넘겨준 jamovi의 판에 맞는 모듈이 된다.
#  jamovi 28의 스토어형 설치본(WindowsApps)은 쓰기 어려우므로 zip 배포본을 풀어 그 안의 bin 폴더를 준다.
#  준비: R에 jmvtools 설치 → install.packages('jmvtools', repos = c('https://repo.jamovi.org', 'https://cran.r-project.org'))
#        jmvtools가 있는 R 라이브러리가 다르면 RLIB=<폴더>로 알려 준다.
J=${1:-"C:/Program Files/jamovi 2.7.41.0/bin"}
H="$(cd "$(dirname "$0")" && pwd)"; V=$(awk '/^Version/{print $2}' "$H/edurobust/DESCRIPTION" | tr -d '\r')
L=${RLIB:-"$(cygpath -m "$USERPROFILE")/AppData/Local/R/win-library/4.5"}
W=${WORK:-"$(mktemp -d)"}/edurobust; mkdir -p "$W"; cp -r "$H/edurobust/." "$W/"; cd "$W" || exit 1
"$L/node/node.exe" "$L/jmvtools/node_modules/jamovi-compiler/index.js" --build . --home "$J" > ../build_log.txt 2>&1
if [ -f "edurobust_$V.jmo" ]; then cp "edurobust_$V.jmo" "$H/" && echo "BUILD_OK edurobust_$V.jmo"
else echo BUILD_FAILED; tail -25 ../build_log.txt; exit 1; fi
