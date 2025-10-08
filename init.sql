-- Основні таблиці
CREATE TABLE students (
    id SERIAL PRIMARY KEY,
    name VARCHAR(255) NOT NULL,
    student_group VARCHAR(50) NOT NULL,
    email VARCHAR(255) UNIQUE NOT NULL
);

CREATE TABLE teachers (
    id SERIAL PRIMARY KEY,
    name VARCHAR(255) NOT NULL,
    position VARCHAR(100),
    email VARCHAR(255) UNIQUE NOT NULL
);

CREATE TABLE topics (
    id SERIAL PRIMARY KEY,
    title VARCHAR(255) NOT NULL,
    description TEXT
);

-- Зв'язки many-to-many
CREATE TABLE topic_students (
    topic_id INTEGER NOT NULL REFERENCES topics(id) ON DELETE CASCADE,
    student_id INTEGER NOT NULL REFERENCES students(id) ON DELETE CASCADE,
    PRIMARY KEY (topic_id, student_id)
);

CREATE TABLE topic_teachers (
    topic_id INTEGER NOT NULL REFERENCES topics(id) ON DELETE CASCADE,
    teacher_id INTEGER NOT NULL REFERENCES teachers(id) ON DELETE CASCADE,
    PRIMARY KEY (topic_id, teacher_id)
);

-- Додаткові таблиці
CREATE TABLE schedule (
    id SERIAL PRIMARY KEY,
    topic_id INTEGER NOT NULL REFERENCES topics(id) ON DELETE CASCADE,
    meeting_date_time TIMESTAMP NOT NULL
);

CREATE TABLE tasks (
    id SERIAL PRIMARY KEY,
    topic_id INTEGER NOT NULL REFERENCES topics(id) ON DELETE CASCADE,
    description TEXT NOT NULL,
    deadline DATE,
    completed BOOLEAN DEFAULT FALSE
);

CREATE TABLE materials (
    id SERIAL PRIMARY KEY,
    topic_id INTEGER NOT NULL REFERENCES topics(id) ON DELETE CASCADE,
    title VARCHAR(255) NOT NULL,
    url VARCHAR(500),
    description TEXT
);

CREATE TABLE questions (
    id SERIAL PRIMARY KEY,
    topic_id INTEGER NOT NULL REFERENCES topics(id) ON DELETE CASCADE,
    student_id INTEGER NOT NULL REFERENCES students(id) ON DELETE CASCADE,
    question_text TEXT NOT NULL,
    question_date TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);

CREATE TABLE answers (
    id SERIAL PRIMARY KEY,
    question_id INTEGER NOT NULL REFERENCES questions(id) ON DELETE CASCADE,
    teacher_id INTEGER NOT NULL REFERENCES teachers(id) ON DELETE CASCADE,
    answer_text TEXT NOT NULL,
    answer_date TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);

-- Індекси для покращення продуктивності
CREATE INDEX idx_topic_students_topic ON topic_students(topic_id);
CREATE INDEX idx_topic_students_student ON topic_students(student_id);
CREATE INDEX idx_topic_teachers_topic ON topic_teachers(topic_id);
CREATE INDEX idx_topic_teachers_teacher ON topic_teachers(teacher_id);
CREATE INDEX idx_schedule_topic ON schedule(topic_id);
CREATE INDEX idx_tasks_topic ON tasks(topic_id);
CREATE INDEX idx_materials_topic ON materials(topic_id);
CREATE INDEX idx_questions_topic ON questions(topic_id);
CREATE INDEX idx_questions_student ON questions(student_id);
CREATE INDEX idx_answers_question ON answers(question_id);
CREATE INDEX idx_answers_teacher ON answers(teacher_id);

-- Тестові дані
INSERT INTO students (name, student_group, email) VALUES
    ('Ivan Petrenko', 'КН-301', 'ivan@student.edu'),
    ('Maria Kovalenko', 'КН-301', 'maria@student.edu'),
    ('Oleksiy Sydorov', 'КН-302', 'oleksiy@student.edu');

INSERT INTO teachers (name, position, email) VALUES
    ('Vasyl Shevchenko', 'Professor', 'v.shevchenko@university.edu'),
    ('Olena Bondarenko', 'Associate Professor', 'o.bondarenko@university.edu');

INSERT INTO topics (title, description) VALUES
    ('Functional Programming', 'Exploring Monads in Haskell'),
    ('SQL Optimization', 'Database Performance Analysis'),
    ('Machine Learning', 'ML Algorithms and Models');

INSERT INTO topic_students (topic_id, student_id) VALUES
    (1, 1), (1, 2), (2, 2), (3, 3);

INSERT INTO topic_teachers (topic_id, teacher_id) VALUES
    (1, 1), (2, 2), (3, 1);

INSERT INTO schedule (topic_id, meeting_date_time) VALUES
    (1, '2024-01-15 10:00:00'),
    (2, '2024-01-16 14:00:00');

INSERT INTO tasks (topic_id, description, deadline, completed) VALUES
    (1, 'Implement Maybe Monad', '2024-01-20', false),
    (2, 'Optimize DB Query', '2024-01-25', false);

INSERT INTO materials (topic_id, title, url, description) VALUES
    (1, 'Learn You a Haskell', 'https://learnyouahaskell.com', 'A comprehensive guide to Haskell'),
    (2, 'PostgreSQL Documentation', 'https://postgresql.org/docs', 'Official PostgreSQL documentation');