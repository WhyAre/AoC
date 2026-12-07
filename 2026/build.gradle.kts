plugins {
  kotlin("jvm") version "2.4.21"
  application
}

application {
  mainClass = providers.gradleProperty("day").map { "${it}Kt" }.orElse("Day01Kt")
}

dependencies {
  implementation("com.google.ortools:ortools-java:9.12.4544")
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
  named<JavaExec>("run") {
    standardInput = System.`in`
  }
}
