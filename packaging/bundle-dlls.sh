#!/usr/bin/env bash
# 在 MSYS2 (MINGW64) shell 中运行，把运行时需要的非系统 DLL 复制到包目录。
#
# 用法:
#   bundle-dlls.sh glut <包目录>   # freeglut + exe/DLL 的全部非系统依赖
#   bundle-dlls.sh mesa <目录>     # Mesa 软件 OpenGL（备用包）+ 依赖
set -euo pipefail

mode="$1"
dest="$2"
bin=/mingw64/bin
mkdir -p "$dest"

is_system() {
  local lower
  lower="$(printf '%s' "$1" | tr '[:upper:]' '[:lower:]')"
  case "$lower" in
    *\\windows\\*|*/windows/*|*system32*|*syswow64*) return 0 ;;
    # OpenGL 必须用 Windows 自带的（走显卡驱动）；即使 MSYS2 里装了 Mesa 也不能打包进主包
    *opengl32.dll|*glu32.dll) return 0 ;;
    *) return 1 ;;
  esac
}

# 用 ntldd -R 递归列出依赖，复制所有不在 Windows 目录下的 DLL。
collect() {
  local target="$1"
  { ntldd -R "$target" 2>/dev/null || true; } | while read -r _name arrow path _rest; do
    [ "$arrow" = "=>" ] || continue
    [ "$path" = "not" ] && continue
    is_system "$path" && continue
    local unix
    unix="$(cygpath -u "$path")"
    if [ -f "$unix" ] && [ ! -f "$dest/$(basename "$unix")" ]; then
      cp "$unix" "$dest/"
      echo "  + $(basename "$unix")"
    fi
  done
}

collect_all() {
  local f
  # 两轮：第二轮覆盖第一轮新复制进来的 DLL
  for _pass in 1 2; do
    for f in "$dest"/*.exe "$dest"/*.dll; do
      [ -f "$f" ] || continue
      echo "deps of $(basename "$f"):"
      collect "$f"
    done
  done
}

case "$mode" in
  glut)
    glut="$(ls "$bin"/libfreeglut*.dll | head -n 1)"
    echo "freeglut: $glut"
    cp "$glut" "$dest/"
    # Haskell 的 GLUT 包用 LoadLibrary("freeglut") / LoadLibrary("glut32") 动态加载
    cp "$glut" "$dest/freeglut.dll"
    cp "$glut" "$dest/glut32.dll"
    collect_all
    for gl in opengl32.dll OPENGL32.dll libgallium_wgl.dll; do
      if [ -f "$dest/$gl" ]; then
        echo "ERROR: $gl must not be in the main package (system OpenGL is required)" >&2
        exit 1
      fi
    done
    ;;
  mesa)
    found=0
    for f in opengl32.dll libgallium_wgl.dll libglapi.dll; do
      if [ -f "$bin/$f" ]; then
        cp "$bin/$f" "$dest/"
        found=1
      fi
    done
    [ "$found" = 1 ] || { echo "Mesa opengl32.dll not found in $bin" >&2; exit 1; }
    collect_all
    ;;
  *)
    echo "unknown mode: $mode" >&2
    exit 2
    ;;
esac

echo "Bundled files in $dest:"
ls -la "$dest"
