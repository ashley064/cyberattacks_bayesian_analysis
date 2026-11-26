#seperate vectors (Emily)
#Extract the four variables from the cleaned data set
cleaned_data=read.csv("cleaned_cyber_data.csv")
country=cleaned_data[["country"]]
motive=cleaned_data[["motive"]]
event_subtype=cleaned_data[["event_subtype"]]
organization=cleaned_data[["organization"]]
