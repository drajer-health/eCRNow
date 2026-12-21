
# Stage 1: Build application
FROM maven:3.9-eclipse-temurin-17 AS build

WORKDIR /java-app

# Copy POM first for dependency caching
COPY pom.xml .

# Download dependencies
RUN mvn -B dependency:go-offline

# Copy source code
COPY srdocekrc ./src

# Build Spring Boot WAR
RUN mvn -B clean package -Dmaven.test.skip=true


# Stage 2: Runtime
FROM eclipse-temurin:17-jre-jammy

WORKDIR /java-app

# Copy executable WAR from build stage
COPY --from=build /java-app/target/ecr-now.war ./ecr-now.war

EXPOSE 8080

# Start application
ENTRYPOINT ["java", "-jar", "ecr-now.war"]
