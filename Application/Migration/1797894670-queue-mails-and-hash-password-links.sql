ALTER TABLE users DROP CONSTRAINT users_password_token_length;
ALTER TABLE users RENAME COLUMN password_token TO password_token_hash;
ALTER TABLE users RENAME CONSTRAINT users_password_token_key TO users_password_token_hash_key;
UPDATE users SET password_token_hash = encode(sha256(convert_to(password_token_hash, 'UTF8')), 'hex') WHERE password_token_hash IS NOT NULL;
ALTER TABLE users ADD CONSTRAINT users_password_token_hash_length CHECK (char_length(password_token_hash) <= 64);

CREATE TYPE appointment_notice AS ENUM ('request_received', 'appointment_confirmed', 'appointment_changed', 'appointment_cancelled', 'cancelled_by_customer');
CREATE TYPE password_link_purpose AS ENUM ('first_access', 'forgotten_password');

CREATE TABLE appointment_mail_jobs (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    updated_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    status JOB_STATUS DEFAULT 'job_status_not_started' NOT NULL,
    last_error TEXT DEFAULT NULL,
    attempts_count INT DEFAULT 0 NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    locked_by UUID DEFAULT NULL,
    run_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    appointment_id UUID NOT NULL,
    notice appointment_notice NOT NULL
);

CREATE TABLE password_link_jobs (
    id UUID DEFAULT uuid_generate_v4() PRIMARY KEY NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    updated_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    status JOB_STATUS DEFAULT 'job_status_not_started' NOT NULL,
    last_error TEXT DEFAULT NULL,
    attempts_count INT DEFAULT 0 NOT NULL,
    locked_at TIMESTAMP WITH TIME ZONE DEFAULT NULL,
    locked_by UUID DEFAULT NULL,
    run_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
    user_id UUID NOT NULL,
    purpose password_link_purpose NOT NULL
);

ALTER TABLE appointment_mail_jobs ADD CONSTRAINT appointment_mail_jobs_ref_appointment_id FOREIGN KEY (appointment_id) REFERENCES appointments (id) ON DELETE CASCADE;
ALTER TABLE password_link_jobs ADD CONSTRAINT password_link_jobs_ref_user_id FOREIGN KEY (user_id) REFERENCES users (id) ON DELETE CASCADE;
