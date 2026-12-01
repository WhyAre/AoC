plugins {
  kotlin("jvm") version "2.4.21"
}

java {
  disableAutoTargetJvm()
}

sourceSets {
  main {
    kotlin.srcDir("src")
  }
}

tasks {
  withType<JavaCompile>().configureEach {
    enabled = false
    sourceCompatibility = "25"
    targetCompatibility = "25"
  }
  wrapper {
    gradleVersion = "9.9.3"
  }
}
