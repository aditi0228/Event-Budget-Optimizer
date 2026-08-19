#' Generate Event Budget Scenarios
#'
#' This function generates realistic event budget scenarios based on a given total budget.
#' The scenarios satisfy practical constraints for venue, catering, decoration, and entertainment
#' @param budget Total event budget(numeric)
#' @param n Number of scenarios to generate(default = 1000)
#' @return A data frame containing possible event budget allocations
#' @export
#' @examples
#' generate_budget_scenarios(300000)
generate_budget_scenarios <- function(budget, n = 1000){
  
  scenarios <- data.frame()
  
  for(i in 1:n){
    
    venue_p <- round(runif(1,0.20,0.40),2)
    catering_p <- round(runif(1,0.30,0.45),2)
    decoration_p <- round(runif(1,0.10,0.20),2)
    
    entertainment_p <- round(1 - (venue_p + catering_p + decoration_p),2)
    
    if(entertainment_p >= 0.05 & entertainment_p <= 0.15){
      
      venue <- round(budget * venue_p)
      catering <- round(budget * catering_p)
      decoration <- round(budget * decoration_p)
      entertainment <- round(budget * entertainment_p)
      
      scenarios <- rbind(
        scenarios,
        data.frame(
          Venue = venue,
          Catering = catering,
          Decoration = decoration,
          Entertainment = entertainment,
          Total = venue + catering + decoration + entertainment
        )
      )
    }
  }
  
  return(unique(scenarios))
}


#' Filter Scenarios by Event Type
#'
#' This function classifies event scenarios and returns only those belonging
#' to a specified event type such as Luxury, Balanced, or Food_Focused.
#'
#' @param data Data frame of event scenarios
#' @param type Event type ("Luxury", "Balanced", "Food_Focused")
#' @return Filtered data frame of scenarios for the selected event type
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' scenarios_by_event_type(data, "Balanced")
scenarios_by_event_type <- function(data, type){
  
  data$Event_Type <- ifelse(data$Venue/data$Total > 0.40,
                            "Luxury",
                            ifelse(data$Catering/data$Total > 0.40,
                                   "Food_Focused",
                                   "Balanced"))
  
  return(subset(data, Event_Type == type))
}


#' Top 5 Event Scenarios by Event Type
#'
#' This function classifies event scenarios into different event types
#' (Luxury, Balanced, Food_Focused) and returns the top 5 scenarios
#' for each category.
#' @param data A data frame containing event budget scenarios
#' @return A list containing top 5 scenarios for each event type
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' top5_event_scenarios(data)
top5_event_scenarios <- function(data){
  
  data$Event_Type <- ifelse(data$Venue/data$Total > 0.40,
                            "Luxury",
                            ifelse(data$Catering/data$Total > 0.40,
                                   "Food_Focused",
                                   "Balanced"))
  
  luxury <- head(data[data$Event_Type == "Luxury", ], 5)
  balanced <- head(data[data$Event_Type == "Balanced", ], 5)
  food <- head(data[data$Event_Type == "Food_Focused", ], 5)
  
  return(list(
    Luxury = luxury,
    Balanced = balanced,
    Food_Focused = food
  ))
  
}


#' Recommend Balanced Event Plan
#'
#' This function selects the most balanced event plan by choosing the scenario
#' whose total cost is closest to the average cost of balanced scenarios.
#' @param data Data frame of event scenarios
#' @return A single recommended event plan
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' recommend_balanced_plan(data)
recommend_balanced_plan <- function(data){
  
  data$Event_Type <- ifelse(data$Venue/data$Total > 0.40,
                            "Luxury",
                            ifelse(data$Catering/data$Total > 0.40,
                                   "Food_Focused",
                                   "Balanced"))
  
  balanced <- data[data$Event_Type=="Balanced",]
  
  target <- mean(balanced$Total)
  
  return(balanced[which.min(abs(balanced$Total - target)),])
}


#' Check Budget Feasibility per Guest
#'
#' This function evaluates whether the given budget satisfies the desired cost per guest
#' and returns all feasible scenarios.
#'
#' @param data Data frame of event scenarios
#' @param guests Number of guests
#' @param cost_per_guest Maximum acceptable cost per guest
#' @return Prints feasible scenarios within the cost per guest limit
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' check_budget_per_guest(data, 150, 2000)
check_budget_per_guest <- function(data, guests, cost_per_guest){
  
  data$Cost_per_guest <- round(data$Total/guests,2)
  
  possible <- data[data$Cost_per_guest <= cost_per_guest,]
  
  if(nrow(possible)==0){
    cat("Budget not sufficient\n")
  } else{
    print(possible)
  }
}


#' Determine Event Type Distribution
#'
#' This function classifies event scenarios into different event types
#' (Luxury, Balanced, Food_Focused) and returns the count of each type.
#' It helps users understand what type of event their budget allows.
#'
#' @param data A data frame containing event budget scenarios
#' @return A table showing the number of scenarios for each event type
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' budget_event_type(data)
budget_event_type <- function(data){
  
  data$Event_Type <- ifelse(data$Venue/data$Total > 0.40,
                            "Luxury",
                            ifelse(data$Catering/data$Total > 0.40,
                                   "Food_Focused",
                                   "Balanced"))
  
  return(table(data$Event_Type))
  
}


#' Find Plan Minimizing Risk of Overspending
#'
#' This function identifies the event scenario that minimizes the risk
#' of overspending by selecting the plan whose total cost is closest
#' to the given budget.
#'
#' @param data A data frame containing event budget scenarios
#' @param budget Total event budget (numeric)
#' @return A single event scenario with minimum deviation from the budget
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' min_overspending_plan(data, 300000)
min_overspending_plan <- function(data, budget){
  
  data$Risk <- abs(data$Total - budget)
  
  best <- data[which.min(data$Risk), ]
  
  return(best)
  
}

#' Cost Driver Analysis using PCA
#'
#' This function performs Principal Component Analysis to identify
#' which components contribute most to variation in event costs.
#'
#' @param data Data frame of event scenarios
#' @return Summary of PCA results
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' cost_driver_analysis(data)
cost_driver_analysis <- function(data){
  
  features <- data[,c("Venue","Catering","Decoration","Entertainment")]
  
  pca <- prcomp(features, scale = TRUE)
  
  return(summary(pca))
}


#' Minimize Dominant Cost Component
#'
#' This function identifies the dominant cost component (the one with the
#' highest average cost across scenarios) and returns the event scenario
#' that minimizes that particular component.
#'
#' @param data A data frame containing event budget scenarios
#' @return A list containing the dominant cost component and the scenario
#' that minimizes that component
#' @export
#' @examples
#' data <- generate_budget_scenarios(300000)
#' minimize_cost_component(data)
minimize_cost_component <- function(data){
  
  component_means <- colMeans(data[, c("Venue", "Catering", "Decoration", "Entertainment")])
  
  dominant <- names(which.max(component_means))
  
  best <- data[which.min(data[, dominant]), ]
  
  return(list(
    Dominant_Component = dominant,
    Scenario = best
  ))
  
}



#' Budget Analysis using Sampling and CLT
#'
#' This function performs sampling-based analysis using the Central Limit Theorem (CLT)
#' to evaluate the reliability of the user's event budget. It repeatedly samples from
#' generated event scenarios to estimate expected cost, variability, and the probability
#' of overspending. It also provides an interpretation of the results.
#'
#' @param data Data frame of event budget scenarios
#' @param budget User's total event budget (numeric)
#' @param sample_size Size of each sample (default = 30)
#' @param B Number of repetitions for simulation (default = 1000)
#'
#' @return A list containing:
#' \describe{
#'   \item{Expected_Cost}{Estimated average event cost}
#'   \item{Variability}{Standard deviation of sample means}
#'   \item{Prob_Overspend}{Probability that average cost exceeds budget}
#'   \item{Interpretation}{Textual summary of budget adequacy}
#' }
#'
#' @export
#'
#' @examples
#' data <- generate_budget_scenarios(300000)
#' budget_clt_analysis(data, 300000)
budget_clt_analysis <- function(data, budget, sample_size = 30, B = 1000){
  
  if(sample_size > nrow(data)){
    stop("Sample size cannot exceed number of scenarios")
  }
  
  if(budget <= 0){
    stop("Budget must be positive")
  }
  
  means <- c()
  
  for(i in 1:B){
    
    sample_data <- sample(data$Total, sample_size, replace = TRUE)
    means[i] <- mean(sample_data)
  }
  
  expected_cost <- mean(means)
  variability <- sd(means)
  prob_overspend <- mean(means > budget)
  
  # Interpretation logic
  interpretation <- if(prob_overspend > 0.6){
    "High risk of overspending. The budget is likely insufficient."
  } else if(prob_overspend > 0.3){
    "Moderate risk of overspending. Budget should be used cautiously."
  } else {
    "Low risk of overspending. Budget is reasonably sufficient."
  }
  
  result <- list(
    Expected_Cost = expected_cost,
    Variability = variability,
    Prob_Overspend = prob_overspend,
    Interpretation = interpretation
  )
  
  return(result)
}



#' Smart Event Budget Planner
#'
#' This function integrates simulation, sampling (CLT), and decision rules
#' to automatically recommend the most suitable event plan based on the
#' user's budget and associated risk.
#'
#' It first evaluates the probability of overspending using the Central
#' Limit Theorem, and then selects an appropriate strategy:
#' - High risk  -> Minimize overspending
#' - Moderate risk -> Balanced plan
#' - Low risk -> Flexible (balanced plan)
#'
#' @param data Data frame of event budget scenarios
#' @param budget User's total event budget (numeric)
#'
#' @return A list containing:
#' \describe{
#'   \item{Analysis}{CLT-based risk analysis}
#'   \item{Recommended_Plan}{Selected event plan}
#'   \item{Strategy}{Decision strategy used}
#' }
#'
#' @export
#'
#' @examples
#' data <- generate_budget_scenarios(300000)
#' smart_event_planner(data, 300000)
smart_event_planner <- function(data, budget){
  
  # Step 1: CLT Analysis
  analysis <- budget_clt_analysis(data, budget)
  
  prob <- analysis$Prob_Overspend
  
  # Step 2: Decision Logic
  if(prob > 0.6){
    
    plan <- min_overspending_plan(data, budget)
    strategy <- "High risk detected: Selecting plan closest to budget to minimize overspending."
    
  } else if(prob > 0.3){
    
    plan <- recommend_balanced_plan(data)
    strategy <- "Moderate risk detected: Selecting balanced plan for stability."
    
  } else {
    
    plan <- recommend_balanced_plan(data)
    strategy <- "Low risk detected: Budget is sufficient, using balanced plan."
  }
  
  # Step 3: Return result
  result <- list(
    Analysis = analysis,
    Recommended_Plan = plan,
    Strategy = strategy
  )
  
  return(result)
}