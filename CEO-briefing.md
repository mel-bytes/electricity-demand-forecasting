# July electricity demand | eSC

## Opening the dashboard

We studied 5,710 homes across South Carolina. Their busiest hour was July 11 at 4 pm, when they used 13,056.64 kWh. Cooling accounted for 59.4% of that hour. That makes cooling a good place to start looking for ways to reduce the peak.

## Choosing a model

We compared three models on the final week of July. XGBoost tracked hourly totals most closely. It underestimated the weekly peak by 1.54%. We used it to estimate demand in a hotter July.

## Planning for warmer weather

We kept the same homes and raised the temperature in every hour. A 5 °F increase raised the modeled peak by 13.4%. A 5 °C increase raised it by 22.3%. These figures cover the homes in our sample before rooftop solar generation.

## Testing a change

We tested a 72 °F setting for 1,060 homes using cooling at 70 °F. In the +5 °C scenario, that moved the model’s peak from 15,919.48 to 15,818.95 kWh.

I recommend comparing the settings in the same homes on similar hot days. We should check comfort, peak demand and evening use before deciding whether to expand the program.
