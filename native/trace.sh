#!/bin/bash
# Runs the game on the JVM with GraalVM's tracing agent, which records everything native-image can't see by
# itself (reflection, JNI, resources, service providers used by Swing, sound and MIDI) into native/config.
# Play a bit: launch, break bricks, catch power-ups, pause, toggle music, redefine keys. Then close the window.
# Running it again merges more into the same config. Metal look, as in the native build (see Main).
set -e
cd "$(dirname "$0")/.."
source native/env.sh
sbt -batch stageJars
"$NIK/bin/java" -Dswing.defaultlaf=javax.swing.plaf.metal.MetalLookAndFeel \
  -agentlib:native-image-agent=config-merge-dir="$CONFIG" -cp "$(classpath)" wall.Main
