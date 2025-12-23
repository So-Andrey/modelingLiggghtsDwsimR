#!/bin/bash

# Директория, где лежит run.sh
SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" &>/dev/null && pwd)

# Проверка, что liggghts из apt доступен
if ! command -v liggghts &> /dev/null; then
    echo "ERROR: liggghts not found. Install with:"
    echo "  sudo apt install liggghts"
    exit 1
fi

# Рабочая директория
cd "$SCRIPT_DIR" || exit 1

# Каталог для вывода
mkdir -p post
rm -f post/*

# Запуск (apt-версия)
time mpirun \
    -np 2 \
    liggghts \
    -in in.liggghts3
