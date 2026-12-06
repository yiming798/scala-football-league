package model

enum Role:
  case Admin
  case Manager
  case Referee
  
enum Position:
  case Goalkeeper
  case Defender
  case Midfielder
  case Forward
  
enum FixtureStatus:
  case Scheduled
  case Played
  
enum EventType:
  case OwnGoal
  case Goal
  case PenaltyGoal

enum MatchOutcome:
  case Win, Draw, Loss