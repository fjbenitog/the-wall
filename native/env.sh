# Shared settings for the native build scripts. Run the scripts from anywhere; they work locally and in CI.

# GraalVM: GRAALVM_HOME when set (CI, graalvm/setup-graalvm), otherwise Liberica NIK installed with sdkman.
NIK="${GRAALVM_HOME:-$HOME/.sdkman/candidates/java/25.0.5.1+1-nik}"
command -v cygpath >/dev/null && NIK=$(cygpath -u "$NIK") # Windows (Git Bash): C:\... to /c/...

case "$(uname -s)" in
  MINGW* | MSYS* | CYGWIN*) OS=windows; SEP=";"; EXE=.cmd ;;
  Darwin)                   OS=macos;   SEP=":"; EXE=    ;;
  *)                        OS=linux;   SEP=":"; EXE=    ;;
esac

CONFIG="native/config" # reflection/resource/JNI config recorded by trace.sh

# The game jar and its libraries, copied to target/jars by `sbt stageJars`.
classpath() { ls target/jars/*.jar | paste -sd "$SEP" -; }
