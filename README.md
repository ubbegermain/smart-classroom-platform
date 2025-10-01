# Smart Classroom Platform

A digital platform for interactive and engaging remote learning built with Clarity smart contracts on Stacks. Two standalone contracts handle attendance tracking and quiz management for educational environments.

## Overview

- attendance-system: Track student participation, attendance records, and engagement metrics
- quiz-engine: Create, deliver, and grade interactive quizzes with instant feedback

No cross-contract calls. Each module operates independently for flexible deployment.

## Features

- Student attendance tracking with participation scoring
- Interactive quiz creation with multiple question types
- Automated grading and instant feedback
- Performance analytics and progress tracking
- Instructor dashboard capabilities
- Student engagement metrics

## Project Structure

- Clarinet.toml: Configuration
- contracts/: Clarity smart contracts (on development branch)
- tests/: Test scaffolding
- settings/: Network configurations

## Branching Strategy

- main: Project initialization and README
- development: Active contract development

## Development

Prerequisites: Node.js, Clarinet, GitHub CLI

Commands:
- npm install
- clarinet check

## Contracts

- attendance-system.clar: Student attendance and participation tracking
- quiz-engine.clar: Quiz creation, delivery, and grading system

License: MIT