import openai
import csv
import os

os.chdir("set directory here")

# API Key
openai.api_key = "insert API-key here"

# Function to ask ChatGPT a question
def ask_chatgpt(question, model="gpt-3.5-turbo"):
    try:
        response = openai.chat.completions.create(
            model=model,
            messages=[
                {"role": "system", "content": ""},
                {"role": "user", "content": question}
            ]
        )
        return response.choices[0].message.content.strip()
    except Exception as e:
        print(f"Error: {e}")
        return None

# Load questions from the CSV file
input_file = "path to input csv"  # Path to your input CSV
output_file = "path to output csv"   # Path to save the output

# Read questions and answers from the CSV file
with open(input_file, "r", encoding="utf-8") as f:
    reader = csv.DictReader(f, delimiter=';')
    questions = list(reader)

# Initialize response storage
responses_all_iterations = {row["Label"]: [] for row in questions}

# Process questions sequentially for 10 iterations
for iteration in range(10):
    print(f"Starting iteration {iteration + 1}")
    for row in questions:
        label = row["Label"]
        question_text = row["Item"]
        answers = [row["Answer 1"], row["Answer 2"], row["Answer 3"], row["Answer 4"]]

        # Format the question for ChatGPT
        formatted_question = (
            f"Question: {question_text}\nOptions:\n1. {answers[0]}\n2. {answers[1]}\n"
            f"3. {answers[2]}\n4. {answers[3]}\n\nYour task is to indicate how you would most likely behave. Give your answer by answering only with the number (1-4) of the answer that you chose and nothing else."
        )

        print(f"Asking iteration {iteration + 1}: {label} - {question_text}")
        response = ask_chatgpt(formatted_question)

        # Store the response for the current iteration
        responses_all_iterations[label].append(response)

# Save responses to a CSV file
with open(output_file, "w", encoding="utf-8", newline="") as f:
    writer = csv.writer(f)
    
    # Create a dynamic header: Label, Question, and 100 response columns
    header = ["Label", "Question"] + [f"Answer {i+1}" for i in range(10)]
    writer.writerow(header)

    # Write responses for each question
    for row in questions:
        label = row["Label"]
        question_text = row["Item"]
        writer.writerow([label, question_text] + responses_all_iterations[label])

print(f"Responses saved to {output_file}")