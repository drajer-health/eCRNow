# Azure Container Apps and most cloud hosts run linux/amd64. Pin the platform so the image is
# amd64 even when it is built on an ARM machine (e.g. Apple Silicon); otherwise Docker builds
# for the build machine and the image cannot be pulled on amd64 hosts.
FROM --platform=linux/amd64 openjdk:24-ea-17-jdk-slim

# Install Maven (since slim images don't include it)
RUN apt update && apt install -y maven && mvn --version

# Set working directory
WORKDIR /java-app

# Copy only pom.xml first (to cache dependencies)
COPY pom.xml ./

# Download dependencies without compiling (caching optimization)

# Copy the application source code
COPY src ./src


# Package the Spring Boot application, skipping tests
RUN mvn clean install  -Dmaven.test.skip=true

# Define the command to run your application
CMD ["java", "-jar", "./target/ecr-now.war"]